#' Calculate COSEWIC IAO and EOO
#'
#' The COSEWIC Index of Area of Occupancy (IAO; also called Area of Occupancy,
#' AOO by the IUCN) and Extent of Occurrence (EOO; IUCN as well) are metrics
#' used to support status assessments for potentially endangered species.
#'
#' Note that the while the IUCN calls this metric AOO, in COSEWIC, AOO is
#' actually a different measure, the *biological* area of occupancy. See the
#' "Distribution" section in '[Instructions for preparing COSEWIC status
#' reports](https://cosewic.ca/index.php/en/instructions-preparing-status-reports.html)'
#' for more details.
#'
#' By default ranges are calculated using all points (`prop_include = 1`)
#' However, if you're working on rough data or want to do a rough first pass,
#' you may wish to use `prop_include = 0.95` to include only 95% of points
#' (based on distance to the centroid). This will ensure outlier observations
#' will not artificially inflate the EOO. Although the IAO is less sensitive to
#' outliers, to maintain consistency in the data the same observations are used
#' in both range calculations.
#'
#' For a final COSEWIC assessment report, however, it is likely better to
#' carefully explore the data to ensure there are no outliers and then use the
#' full data set (i.e. use the default of `prop_include = 1`).
#'
#' The IAO is calculated by first assessing large grids (10x large than the
#' specified size). Only then are smaller grids created within large grid cells
#' containing observations. This speeds up the process by avoiding the creation
#' of grids in areas where there are no observations. This means that the plots
#' and spatial objects may not have grids over large areas lacking observations.
#' See examples.
#'
#' Either points or polygons can be use as the initial observations ranges are
#' calculated from. However, note that if using polygons, the final value for
#' the Number of records in an IAO grid cell represent the number of polygons,
#' rather than actual observations.
#'
#' Details on how IAO and EOO are calculated and used
#'
#' - COSEWIC - [Guidelines for use of the Index of Area of Occupancy in COSEWIC
#'   Assessments](https://cosewic.ca/index.php/en/reports/preparing-status-reports/guidelines-index-area-occupancy.html)
#' - COSEWIC - [Instructions for preparing COSEWIC status
#' reports](https://cosewic.ca/index.php/en/instructions-preparing-status-reports.html)
#' - COSEWIC - [Table 2 COSEWIC quantitative criteria and guidelines for the
#'   status assessment of Wildlife
#'   Species](https://cosewic.ca/index.php/en/assessment-process/cosewic-assessment-process-categories-and-guidelines/quantitative-criteria.html)
#'
#' @param df_db Either data frame, a spatial data frame (containing all POINTs
#'   or all (MULTI)POLYGONs), or a connection to database with
#'   `naturecounts` table.
#' @param record Character. Name of the column containing record identification.
#' @param coord_lon Character. Name of the column containing longitude.
#' @param coord_lat Character. Name of the column containing latitude.
#' @param group Character. Name of the column containing group identification.
#'   By default this is `species_id` in NatureCounts data.
#' @param prop_include Numeric. The proportion of points to include in the range
#'   calculations (applies to both IAO and EOO calculations). This proportion of
#'   points closest to the centroid of the data are retained. Defaults to 1 for
#'   100% of points. Note that you may wish to use 0.95 to omit potential
#'   outlier points.
#' @param iao_grid_size_km Numeric. Size of grid (km) to use when calculating
#'   IAO. Default is COSEWIC requirement (2km, meaning 2x2km grids of 4km2). Use
#'   caution if changing.
#' @param iao_grid sf Polygon. Supply your own IAO grid rather than creating
#'   one. The CRS of this grid must be the same as `crs`.
#' @param iao_buffer Numeric. Only relevant if `iao_grid = NULL`. The number of
#'   km to buffer the map of Canada by before creating the IAO grid (defaults to
#'   500km). Helps to ensure that all observations are included, but that any
#'   clearly external observations are omitted. Note this may need to be set
#'   quite high to include oceanic islands not captured by Natural Earth's map
#'   of Canada.
#' @param eoo_clip sf (Multi)Polygon. A spatial object to clip the EOO to. May
#'   be relevant when calculating EOOs for complex regions (i.e. long curved
#'   areas) to avoid including area which cannot have observations.
#' @param filter_unique Logical. Whether to filter observations to unique
#'   locations. Use this only if there are too many data points to work with.
#'   This changes the nature of what an observation is, and may also affect
#'   which observations are omitted if using `prop_include < 1`.
#' @param spatial Logical. Whether to return sf spatial objects showing
#'   calculations. If `TRUE` (default) returns a list spatial data frames, `iao`
#'   and `eoo`. If `FALSE` returns a data frame with IAO and EOO values.
#' @param species Deprecated. Use `groups`.
#' @param eoo_p Deprectated. User `prop_include`.
#'
#' @inheritParams args
#'
#' @return If `spatial = TRUE`, a list with two spatial data frames, `iao` and
#'   `eoo`. Otherwise a data frame.
#'
#'  (Spatial) data frames contain the following columns
#'   - Group column (defined by `group`, defaults to `species_id`)
#'   - `n_records_total` - Total number of records used to create ranges (after
#'     filtering if `prop_include < 1`)
#'   - `prop_include` - The proportion of original points included in these
#'     calculations
#'
#'  Additionally the `iao` data frame contains
#'   - `grid_id` - ID number for grid cells
#'   - `n_records` - Number of records in that grid cell
#'   - `min_record` - Minimum number of records across all cells
#'   - `max_record` - Maximum number of records across all cells
#'   - `median_record` - Median number of records across all cells
#'   - `grid_size_km` - IAO cell size in km (i.e. width)
#'   - `n_occupied` - Across all cells, number of IAO cells with at least one record
#'   - `iao` - IAO value (`grid_size_km`^2 * `n_occupied`)
#'
#'  Additionally the `eoo` data frame contains
#'   - `eoo` - EOO area calculated from the Convex Hull
#'
#' @examplesIf requireNamespace("naturecounts", quietly = TRUE)
#' # Using the included, test data on black-capped chickadees
#'
#' r <- cosewic_ranges(naturecounts::bcch)
#' r
#'
#' r <- cosewic_ranges(naturecounts::bcch, spatial = FALSE)
#' r
#'
#' # Calculate for multiple groups
#' mult <- rbind(naturecounts::bcch, naturecounts::hofi)
#' r <- cosewic_ranges(mult)
#' r <- cosewic_ranges(mult, spatial = FALSE)
#'
#' # Consider the Ontario MNR Lambert projection (all observations are in Ontario)
#' r2 <- cosewic_ranges(mult, crs = 3162)
#'
#' # Clip to a specific region
#' @examplesIf requireNamespace("naturecounts", quietly = TRUE) & requireNamespace("rnaturalearth", quietly = TRUE) & requireNamespace("rnaturalearthhires", quietly = TRUE)
#'
#' library(rnaturalearth)
#' ON <- ne_states("Canada") |>
#'   dplyr::filter(postal == "ON")
#'
#' r <- cosewic_ranges(mult)
#' cosewic_plot(r, map = ON) # No clip
#'
#' r <- cosewic_ranges(mult, eoo_clip = ON)
#' cosewic_plot(r, map = ON) # With clip
#'
#' # Use a custom IAO grid
#'
#' # Load the demo grid for the bcch data set
#' grid <- sf::st_read(system.file(
#'   "extdata",
#'   "iao_bcch_grid.gpkg",
#'   package = "naturetools"
#' ))
#' r <- cosewic_ranges(naturecounts::bcch, iao_grid = grid)
#' cosewic_plot(r)
#'
#' # Slight differences when compared to internally created grid,
#' # just due to where the observations line up
#' r <- cosewic_ranges(naturecounts::bcch)
#' cosewic_plot(r)
#'
#' # Adjust the buffer for Oceanic islands not included in Natural Earth's map
#' # of Canada
#' auklet <- data.frame(
#'   record_id = 1:5,
#'   latitude = 50.85,
#'   longitude = -145.07,
#'   species_id = "auklet"
#' )
#'
#' # r <- cosewic_ranges(auklet)  # Errors
#' r <- cosewic_ranges(auklet, iao_buffer = 1000)  # No error
#'
#' # Calculate ranges on polygons rather than points
#' r <- cosewic_ranges(colony, record = NULL)
#'
#' @export

cosewic_ranges <- function(
  df_db,
  record = "record_id",
  coord_lon = "longitude",
  coord_lat = "latitude",
  group = "species_id",
  prop_include = 1,
  iao_grid_size_km = 2,
  iao_grid = NULL,
  iao_buffer = 500,
  eoo_clip = NULL,
  crs = "ESRI:102001",
  which = c("eoo", "iao"),
  filter_unique = FALSE,
  spatial = TRUE,
  species,
  eoo_p
) {
  if (!missing(species)) {
    warning(
      "`species` is deprecated. Please use `group` instead",
      call. = FALSE
    )
    group <- species
  }

  if (!missing(eoo_p)) {
    #fmt: skip
    warning(
      "`eoo_p` is deprecated.\n",
      "`prop_include` now defines the proportion ",
      "of observations included in both IAO and EOO calculations.\n",
      "Setting `prop_include = ", eoo_p, "`",
      call. = FALSE
    )
    prop_include <- eoo_p
  }

  # Checks
  have_pkg_check("sf")
  df <- df_db_check(df_db)
  which_check(which)
  if (prop_include > 1 || prop_include < 0) {
    stop("`prop_include` must be a proportion between 0 and 1", call. = FALSE)
  }

  # Alerts
  rlang::inform(
    paste0(
      "(This message is shown once per session)\n",
      "As of naturecounts v0.5.0 `cosewic_ranges()` now uses `prop_include = 1` ",
      "instead of `eoo_p = 0.95`. \nThis defines the proportion of ",
      "observations used in both IAO and EOO calculations.\n",
      "The default is `prop_include = 1` (include all observations)."
    ),
    .frequency = "once",
    .frequency_id = "eoo_p"
  )

  # Coords
  if (!inherits(df, "sf")) {
    if (!all(c(coord_lat, coord_lon) %in% names(df))) {
      stop(
        "`coord_lat` and `coord_lon` must be columns in `df_db`",
        call. = FALSE
      )
    } else if (!all(is.numeric(df[[coord_lat]]), is.numeric(df[[coord_lat]]))) {
      stop("`coord_lat` and `coord_lon` must be numeric", call. = FALSE)
    }
  }

  # Clip
  if (
    !is.null(eoo_clip) &&
      !inherits(eoo_clip, "sf") &&
      !all(sf::st_is(eoo_clip, c("POLYGON", "MULTIPOLYGON")))
  ) {
    stop("If provided, `eoo_clip` must be an sf polygon object", call. = FALSE)
  }

  # IAO Grid
  if (
    !is.null(iao_grid) &&
      !inherits(iao_grid, "sf") &&
      !all(sf::st_is(eoo_clip, c("POLYGON", "MULTIPOLYGON")))
  ) {
    stop("If provided, `iao_grid` must be an sf polygon object", call. = FALSE)
  }
  # Check custom grid
  if (!is.null(iao_grid) && sf::st_crs(iao_grid) != sf::st_crs(crs)) {
    stop("`crs` must match the CRS of `iao_grid`", call. = FALSE)
  }

  # Columns
  if (!is.null(group) && !group %in% names(df)) {
    warning(
      "Column \"",
      group,
      "\" not found in `df_db`. ",
      "Treating data as single group.\n",
      "Use `group = NULL` to remove this warning or ",
      "`group = \"COLUMN_NAME\"` to specify the group id column.",
      call. = FALSE
    )
    df[[group]] <- "PLACEHOLDER"
  }
  if (is.null(group)) {
    group <- "species_id"
    df[[group]] <- "PLACEHOLDER"
  }

  if (!is.null(record) && !record %in% names(df)) {
    warning(
      "Column \"",
      record,
      "\" not found in `df_db`. ",
      "Using row number as record id.\n",
      "use `record = NULL` to remove this warning or ",
      "`record = \"COLUMN_NAME\"` to specify the record id column.",
      call. = FALSE
    )
    df[[record]] <- dplyr::row_number(df[[1]])
  }

  if (is.null(record)) {
    record <- "record_id"
    df[[record]] <- dplyr::row_number(df[[1]])
  }

  # Filter to unique locations?
  if (filter_unique) {
    if (inherits(df, "sf")) {
      warning(
        "Filtering to unique lat/lon locations is only available for non-spatial data frames",
        call. = FALSE
      )
    } else {
      warning(
        "Filtering to unique lat/lon locations (records now equal locations).\n",
        dplyr::if_else(
          prop_include != 1,
          paste0(
            "This may bias which observations are filtered out with `prop_include = ",
            prop_include,
            "`\n"
          ),
          ""
        ),
        "Only do this if the number of observations is too high to process",
        call. = FALSE
      )

      df <- df %>%
        dplyr::select(
          dplyr::all_of(c(group, coord_lon, coord_lat))
        ) %>%
        dplyr::distinct() %>%
        dplyr::mutate(!!record := 1:dplyr::n())
    }
  }

  df_sf <- prep_spatial(
    df,
    coords = c(coord_lon, coord_lat),
    extra = c(record, group),
    crs = crs,
    p = prop_include,
    check_projected = TRUE
  )

  n <- dplyr::count(
    sf::st_drop_geometry(df_sf),
    .data[[group]],
    name = "n_records_total"
  )

  # Calculate
  # Use split to maintain lists which keep the spatial aspect, nested not so much

  ranges <- tidyr::nest(df_sf, .by = dplyr::all_of(group)) %>%
    dplyr::left_join(n, by = group) %>%
    dplyr::relocate(dplyr::all_of(group), "n_records_total")

  if ("iao" %in% which) {
    iao <- dplyr::mutate(
      ranges,
      iao = purrr::map(
        .data[["data"]],
        \(x) {
          cosewic_iao(
            df_sf = x,
            cell_size = iao_grid_size_km,
            record = record,
            spatial = spatial,
            buffer = .env$iao_buffer,
            crs = .env$crs,
            grid = iao_grid
          )
        }
      )
    ) %>%
      dplyr::select(-"data") %>%
      tidyr::unnest("iao")
  }

  if ("eoo" %in% which) {
    eoo <- dplyr::mutate(
      ranges,
      eoo = purrr::map(
        .data[["data"]],
        \(x) cosewic_eoo(x, clip = eoo_clip, spatial)
      )
    ) %>%
      dplyr::select(-"data") %>%
      tidyr::unnest("eoo")

    if ("iao" %in% which) {
      # Check eoo size
      i <- iao %>%
        sf::st_drop_geometry() %>%
        dplyr::select(dplyr::all_of(c(group, "iao"))) %>%
        dplyr::distinct()

      if (any(eoo$eoo < unique(i$iao))) {
        s <- unique(eoo[[group]][eoo$eoo < i$iao])
        message(
          "EOO is less than IAO for group ",
          paste0(s, collapse = ", "),
          ".\n",
          "This can occur if there are very few, clustered records.\n",
          "Making EOO equal to IAO.\n(see 'Instructions for preparing COSEWIC ",
          "status reports' in ?cosewic_ranges)"
        )
        eoo$eoo[eoo$eoo < i$iao] <- i$iao
      }
    }

    eoo
  }

  if (all(unique(df[[group]]) == "PLACEHOLDER")) {
    if ("iao" %in% which) {
      iao <- dplyr::select(iao, -dplyr::all_of(group))
    }
    if ("eoo" %in% which) {
      eoo <- dplyr::select(eoo, -dplyr::all_of(group))
    }
    group <- NULL
  }

  if (spatial) {
    ranges <- list()
    if ("iao" %in% which) {
      ranges <- append(ranges, list(iao = sf::st_as_sf(iao)))
    }
    if ("eoo" %in% which) {
      ranges <- append(ranges, list(eoo = sf::st_as_sf(eoo)))
    }
  } else {
    if (all(c("iao", "eoo") %in% which)) {
      ranges <- dplyr::full_join(
        iao,
        eoo,
        by = c(group, "n_records_total", "prop_include")
      ) %>%
        dplyr::relocate("prop_include", .after = dplyr::last_col())
    } else if ("iao" %in% which) {
      ranges <- iao
    } else {
      ranges <- eoo
    }
  }

  ranges
}

cosewic_iao <- function(
  df_sf,
  cell_size,
  record,
  spatial,
  buffer = 500,
  crs,
  grid = NULL
) {
  if (is.null(grid)) {
    grid <- iao_grid(df_sf, record, buffer, crs, cell_size)
  } else {
    grid <- custom_grid(df_sf, grid)
  }

  counts <- iao_counts(df_sf, record, grid)

  iao_full <- sf::st_drop_geometry(grid) %>%
    dplyr::select("grid_id") %>%
    dplyr::left_join(counts, by = "grid_id") %>%
    dplyr::mutate(n_records = dplyr::coalesce(.data$n_records, 0L)) %>%
    dplyr::as_tibble()

  iao <- iao_full %>%
    dplyr::filter(.data$n_records > 0) %>%
    dplyr::summarize(
      min_record = min(.data$n_records),
      max_record = max(.data$n_records),
      median_record = stats::median(.data$n_records),
      grid_size_km = grid$cell_size[1],
      n_occupied = dplyr::n(),
      iao = .data$n_occupied * .data$grid_size_km^2
    ) |>
    dplyr::mutate(prop_include = .env$df_sf$prop_include[1])

  if (spatial) {
    iao <- dplyr::right_join(grid, iao_full, by = "grid_id") %>%
      dplyr::select(-"cell_size") %>%
      dplyr::bind_cols(iao)
  }

  iao
}

cosewic_eoo <- function(df_sf, clip, spatial) {
  # Get initial EOO

  eoo <- df_sf %>%
    sf::st_union() %>%
    sf::st_convex_hull() %>%
    sf::st_as_sf()

  if (!is.null(clip)) {
    clip <- sf::st_transform(clip, sf::st_crs(eoo))
    eoo_clipped <- sf::st_intersection(
      sf::st_set_agr(eoo, "constant"),
      sf::st_set_agr(clip, "constant")
    )
    if (nrow(eoo_clipped) == 0) {
      warning(
        "Clipping the EOO results in no EOO, using non-clipped EOO instead",
        call. = FALSE
      )
    } else {
      eoo <- eoo_clipped
    }
  }

  eoo <- eoo %>%
    dplyr::mutate(
      eoo = sf::st_area(eoo),
      eoo = units::set_units(.data$eoo, "km^2"),
      prop_include = .env$df_sf$prop_include[1]
    )

  if (!spatial) {
    eoo <- sf::st_drop_geometry(eoo)
  }

  eoo
}


prep_spatial <- function(
  df,
  coords = c("longitude", "latitude"),
  extra = "record_id",
  crs,
  p,
  check_projected = TRUE
) {
  if (check_projected && sf::st_is_longlat(sf::st_crs(crs))) {
    stop(
      "CRS is unprojected, area calculations should use a projected CRS.",
      call. = FALSE
    )
  }

  if (!inherits(df, "sf")) {
    if (anyNA(df[coords])) {
      n <- which(is.na(df[[coords[1]]]) | is.na(df[[coords[2]]]))
      if (length(n) > 10) {
        n <- paste0(paste0(n[1:10], collapse = ", "), "...")
      } else {
        n <- paste0(n, collapse = ", ")
      }
      warning("Removing missing coordinates in rows: ", n, call. = FALSE)
    }

    df_sf <- df %>%
      tidyr::drop_na(dplyr::all_of(coords)) %>%
      dplyr::select(dplyr::all_of(c(extra, coords))) %>%
      sf::st_as_sf(coords = coords, crs = 4326)
  } else {
    if (
      !all(sf::st_geometry_type(df) %in% c("POLYGON", "MULTIPOLYGON")) &&
        !all(sf::st_geometry_type(df) %in% "POINT")
    ) {
      stop(
        "If `df_db` is a spatial data frame, it must contain all point features, or all (MULTI)POLYGON features, nothing else and not a mix.",
        call. = FALSE
      )
    }
    df_sf <- df
  }

  df_sf <- df_sf %>%
    sf::st_transform(crs) %>%
    sf::st_set_agr("constant")

  df_sf <- filter_spatial(df_sf, p)

  df_sf
}

filter_spatial <- function(df_sf, p) {
  if (p != 1) {
    center <- df_sf %>%
      sf::st_union() %>%
      sf::st_convex_hull() %>%
      sf::st_centroid()

    df_sf <- df_sf %>%
      dplyr::mutate(
        dist = sf::st_distance(.data$geometry, .env$center)[, 1]
      ) %>%
      dplyr::filter(.data$dist <= stats::quantile(.data$dist, .env$p)) %>%
      dplyr::select(-"dist")
  }

  df_sf <- dplyr::mutate(df_sf, prop_include = .env$p)

  df_sf
}


#' Map of Canada
#'
#' Wrapper around `rnaturalearth::ne_countries()` to creates a simple features
#' basic map of Canada with a custom CRS (3347, Statistics Canada Lambert by
#' default).
#'
#' @inheritParams args
#'
#' @return sf data frame
#' @export
#'
#' @examples
#' map_canada()
#'
#' plot(map_canada())
#'
#' library(ggplot2)
#' ggplot(data = map_canada()) + geom_sf()

map_canada <- function(crs = 3347) {
  have_pkg_check("rnaturalearth")
  have_pkg_check("sf")

  # TODO: revert to no suppression once sf migration complete
  suppressPackageStartupMessages({
    rnaturalearth::ne_countries(country = "Canada", returnclass = "sf") %>%
      sf::st_transform(crs = crs)
  })
}
