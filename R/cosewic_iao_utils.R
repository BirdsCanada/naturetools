#' Create IAO grid
#'
#' Using an existing grid as a starting point, create a grid filtered to the
#' spatial area covered.
#'
#' Note: Faster grids https://github.com/r-spatial/sf/issues/1579
#'
#' @param df_sf Spatial data frame of points/polygons.
#' @param record Character. Name of the column containing record identification.
#' @param grid Spatial grid as the starting point.
#' @param cell_size Cell size as a units object. Typically 2x2km or 4km^2
#'
#' @returns Fine scale grid with the correct IAO cell size
#'
#' @noRd

iao_grid <- function(df_sf, record, buffer, crs, cell_size) {
  grid <- grid_canada(buffer = buffer, crs = crs)

  cell_size <- units::as_units(cell_size, "km")

  # Check if all points in grid
  missing <- !sf::st_within(df_sf, sf::st_union(grid), sparse = FALSE)
  if (any(missing)) {
    ids <- df_sf[[record]][which(missing)]
    message(
      paste0(
        "  Some observations not within the limits of Canada and a ",
        buffer,
        "km buffer",
        "\n  Omitting record(s) for IAO calculations: "
      ),
      paste0(ids, collapse = ", ")
    )
    df_sf <- dplyr::filter(df_sf, !.data[[record]] %in% ids)

    if (nrow(df_sf) == 0) {
      stop(
        "No observations remaining. Consider increasing `iao_buffer`",
        call. = FALSE
      )
    }
  }

  grid_lg <- grid_filter(grid, df_sf, cell_size = cell_size * 5) |>
    dplyr::bind_rows()

  grid <- grid_filter(grid_lg, df_sf, cell_size = cell_size) |>
    dplyr::bind_rows() |>
    dplyr::mutate(grid_id = 1:dplyr::n(), cell_size = .env$cell_size)

  grid
}

custom_grid <- function(df_sf, grid) {
  # Prepare custom grid
  grid <- dplyr::mutate(grid, grid_id = dplyr::row_number())
  cell_area <- stats::median(sf::st_area(grid))

  # Crop grid to spatial extent of the data, buffered by one cell to prevent
  # clipping edge records.
  cell_width <- sqrt(units::drop_units(cell_area))
  cell_size <- sqrt(units::set_units(cell_area, "km2"))

  data_extent <- sf::st_bbox(df_sf) + c(-1, -1, 1, 1) * cell_width
  cell_area <- stats::median(sf::st_area(grid))

  grid <- sf::st_crop(sf::st_set_agr(grid, "constant"), data_extent) |>
    dplyr::mutate(cell_size = .env$cell_size)

  # Inform user in case unexpected
  message("User-provided grid has cell size of ", format(cell_size))

  grid
}

#' Create grid across Canada
#'
#' @param cell_size Numeric. Size of grid (km) to use when creating grid.
#'   If using this grid as input to `cosewic_ranges()`, should use default
#'   COSEWIC grid size of 2.
#' @param buffer Numeric. Extra buffer (km) to add around the outline of Canada
#'   before calculating grid.
#' @param crs Character. CRS for the grid to create.
#'
#' @return sf data frame with polygon grid
#' @export
#'
#' @examples
#'
#' gc <- grid_canada(200)
#' gc_buff <- grid_canada(200, buffer = 0)
#'
#' # Plot to illustrate
#' library(ggplot2)
#' ggplot() +
#'   geom_sf(data = gc) +
#'   geom_sf(data = map_canada(), fill = NA) +
#'   labs(caption = "200km buffer")
#'
#' ggplot() +
#'   geom_sf(data = gc_buff) +
#'   geom_sf(data = map_canada(), fill = NA) +
#'   labs(caption = "No buffer")

grid_canada <- function(cell_size = 200, buffer = 500, crs = "ESRI:102001") {
  have_pkg_check("sf")

  map_canada(crs = crs) |>
    sf::st_buffer(units::set_units(buffer, "km")) |>
    make_grid(cell_size) |>
    sf::st_as_sf() |>
    dplyr::mutate(grid_ca_id = 1:dplyr::n(), grid_size = .env$cell_size)
}


#' Filter df by a grid and create a smaller grid
#'
#' @param grid sf polygon grid
#' @param df_sf sf data frame
#' @param cell_size Numeric. Cell size in km
#'
#' @examples
#' # Convert to spatial
#' bcch_sf <- sf::st_as_sf(naturecounts::bcch, coords = c("longitude", "latitude"), crs = 4326)
#' grid_filter(grid_canada(), bcch_sf, cell_size = 5)
#'
#' @noRd
grid_filter <- function(grid, df_sf, cell_size, verbose = TRUE) {
  if (sf::st_crs(grid) != sf::st_crs(df_sf)) {
    if (verbose) {
      message("Transforming `df_sf` to CRS of `grid`")
    }
    df_sf <- sf::st_transform(df_sf, sf::st_crs(grid))
  }

  g <- sf::st_filter(grid, df_sf) |>
    dplyr::mutate(id = 1:dplyr::n())

  split(g, g$id) |>
    purrr::map(~ make_grid(.x, cell_size))
}

make_grid <- function(df_sf, cell_size) {
  if (sf::st_crs(df_sf)$units_gdal == "degree") {
    stop(
      "Cannot create IAO grids with unprojected (geographic) Coordinate Reference Systems",
      call. = FALSE
    )
  }
  cell_size <- units::set_units(cell_size, "km")
  cell_size <- units::set_units(cell_size, "m")
  cell_size <- as.numeric(cell_size)

  df_sf |>
    sf::st_bbox() |>
    wk::as_rct() |>
    wk::grd(dx = cell_size, dy = cell_size) |>
    sf::st_as_sf()
}

iao_counts <- function(df_sf, record, grid) {
  # Allow 1mm differences for rounding errors on edges
  fudge_dist <- units::set_units(0.001, "m", mode = "standard")

  if (all(sf::st_geometry_type(df_sf) %in% c("POLYGON", "MULTIPOLYGON"))) {
    # Assign each observation polygon to a series of grid cell: by intersection
    cell <- sf::st_intersects(df_sf, grid) |>
      apply(2, sum)

    # Ensure all polygons within grid cells
    if (length(cell) == 0) {
      stop("No records within IAO grid", call. = TRUE)
    }
    outside <- sf::st_distance(df_sf, grid[cell > 0, ]) |>
      apply(2, \(x) {
        x1 <- units::set_units(x, "m", mode = "standard")
        x2 <- units::set_units(0.001, "m", mode = "standard")
        all(x1 > fudge_dist)
      })
  } else {
    # Assign each observation point to a grid cell: first nearest cell
    cell <- sf::st_nearest_feature(df_sf, grid)
    # Ensure all points assigned very close grid cell
    dist <- sf::st_distance(df_sf, grid[cell, ], by_element = TRUE)
    dist <- units::set_units(dist, "m", mode = "standard")
    outside <- dist > fudge_dist
  }

  # Check if we have any points or polygons far away
  #   If so, grid isn't the right size
  if (any(outside)) {
    stop(
      "Some records are not within the IAO grid: ",
      paste0(df_sf[[record]][outside], collapse = ", "),
      call. = FALSE
    )
  }

  # Count the observations per cell
  if (all(sf::st_geometry_type(df_sf) %in% c("POLYGON", "MULTIPOLYGON"))) {
    # Polygons
    counts <- data.frame(
      grid_id = grid$grid_id[cell > 0],
      n_records = cell[cell > 0]
    )
  } else {
    # Points
    counts <- dplyr::count(
      data.frame(grid_id = grid$grid_id[cell]),
      .data$grid_id,
      name = "n_records"
    )
  }

  counts
}
