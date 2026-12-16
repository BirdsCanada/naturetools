#' Plot COSEWIC IAO and EOO
#'
#' Creates a plot of COSEWIC ranges for illustration and checking. **Note**: If
#' using maptiles from OpenStreetMap ("osm", the default) in a public
#' document/website/etc., you must [attribute
#' OpenStreetMap](https://osmfoundation.org/wiki/Licence/Attribution_Guidelines).
#'
#' @param ranges List. Output of `cosewic_ranges()` with `spatial = TRUE`.
#' @param points Data frame, a spatial data frame (containing all POINTs or all
#'   (MULTI)POLYGONs), or a connection to database with `naturecounts` table.
#'   Optional raw data to add to the plot (not filtered, regardless if a
#'   `prop_include < 1` was used in `cosewic_ranges()`.
#' @param grid sf data frame. Optional grid over which to summarize IAO values
#'   (useful for species with many points over a broad distribution).
#' @param map Character or sf data frame. Underlying base map over which to plot
#'   the values.. "osm" by default to use OpenStreetMap base maps via
#'   `ggspatial::annotation_map_tile()`. Can be one of `rosm::osm.types()`, a sf
#'   polygon base map, or `NULL` for no base map.
#' @param iao_prop Logical. Whether to show IAO as a proportion for
#'   easier plotting of multiple groups (allows collecting legends by
#'   the patchwork package).
#' @param group Character. Name of the column containing group identification.
#'   By default this is `species_id` in NatureCounts data.
#' @param title Character. Optional title to add to the map. Can be a named by
#'  group vector to supply different titles for different groups.
#' @param zoomin Numeric. Zoom adjustment for
#'   `ggspatial::annotation_map_tile()`. Only applies if map defines a map tile
#'   (e.g., "osm")
#' @param arrow_location Character. Location for the North arrow, one of 'tr',
#' 'tl', 'br', or 'bl', for top right, top left, etc. `NULL` omits the arrow.
#' @param scale_location Character. Location for the map scale, one of 'tr',
#' 'tl', 'br', or 'bl', for top right, top left, etc. `NULL` omits the scale.
#' @param tile_alpha Numeric. Transparency of the IAO grid cells.
#' @param species Deprecated. Use `groups`.
#'
#' @inheritParams args
#'
#' @return ggplot2 map
#' @export
#'
#' @examplesIf requireNamespace("naturecounts", quietly = TRUE)
#' r <- cosewic_ranges(naturecounts::bcch)
#' cosewic_plot(r)
#' cosewic_plot(r, points = naturecounts::bcch)
#'
#' # Only one or the other
#' cosewic_plot(r, which = "eoo", points = naturecounts::bcch)
#' cosewic_plot(r, which = "iao")
#'
#' # Use a different CRS for the map (only applies if not using map tiles)
#' cosewic_plot(r, crs = 3347) # No change
#' cosewic_plot(r, map = map_canada(), crs = 3347)
#'
#' # Summarize IAO over larger grid
#' cosewic_plot(
#'   r,
#'   grid = grid_canada(50),
#'   map = map_canada(),
#'   title = "Black-capped chickadees"
#' )
#'
#' # Plot multiple groups - separate plots
#' m <- rbind(naturecounts::bcch, naturecounts::hofi)
#' r <- cosewic_ranges(m)
#' p <- cosewic_plot(r)
#' p[[1]]
#' p[[2]]
#'
#' # Plot multiple groups - Use IAO as a proportion for identical legends
#' p <- cosewic_plot(
#'   r,
#'   iao_prop = TRUE,
#'   title = c("14280" = "Black-capped chickadees", "20350" = "House Finches")
#' )
#'
#' # Use patchwork to combine into a single figure
#' if(requireNamespace("patchwork", quietly = TRUE)) {
#'   library(patchwork)
#'   wrap_plots(p) +
#'     plot_layout(guides = "collect")
#' }
#'
#' # Calculate ranges on polygons rather than points
#' r <- cosewic_ranges(colony, record = NULL)
#' p <- cosewic_plot(r, points = colony)

cosewic_plot <- function(
  ranges,
  which = c("eoo", "iao"),
  points = NULL,
  grid = NULL,
  map = "osm",
  iao_prop = FALSE,
  crs = NULL,
  group = "species_id",
  title = "",
  zoomin = -1,
  arrow_location = "tr",
  scale_location = "br",
  tile_alpha = 0.85,
  verbose = TRUE,
  species
) {
  if (!missing(species)) {
    warning(
      "`species` is deprecated. Please use `group` instead",
      call. = FALSE
    )
    group <- species
  }

  have_pkg_check(c("sf", "ggplot2", "ggspatial", "prettymapr", "rosm"))
  which_check(which)

  for (x in which) {
    sf_check(ranges[[x]], name = "ranges")
  }

  # Extract ranges
  if ("iao" %in% which) {
    ranges[["iao"]] <- dplyr::filter(ranges[["iao"]], .data$n_records > 0)
  }

  # Check Group Columns
  cols <- purrr::map(ranges, names) |> purrr::list_c()
  if (!is.null(points)) {
    cols_p <- purrr::map(points, names) |> purrr::list_c()
  }
  if (is.null(group)) {
    group <- "PLACEHOLDER"
    ranges$eoo[[group]] <- "PLACEHOLDER"
    ranges$iao[[group]] <- "PLACEHOLDER"
    if (!is.null(points)) {
      points[[group]] <- "PLACEHOLDER"
    }
  } else if (!group %in% cols) {
    if (!is.null(points) && !group %in% cols_p) {
      msg <- "`ranges` or `points`. "
    } else {
      msg <- "`ranges`. "
    }
    warning(
      "Column \"",
      group,
      "\" not found in spatial data in ",
      msg,
      "Treating data as single group.\n",
      "Use `group = NULL` to remove this warning or ",
      "`group = \"COLUMN_NAME\"` to specify the group id column.",
      call. = FALSE
    )
    ranges$eoo[[group]] <- "PLACEHOLDER"
    ranges$iao[[group]] <- "PLACEHOLDER"
    if (!is.null(points)) {
      points[[group]] <- "PLACEHOLDER"
    }
  }

  sp <- purrr::map(ranges, group) |>
    purrr::list_c() |>
    unique()

  # Check/set titles
  if (length(title) > 1 && !all(names(title) %in% sp)) {
    stop(
      "`title` must be a named vector matching 'group' ids if providing more than one",
      call. = FALSE
    )
  }

  g <- list()

  if (all(title == "") && sp[1] != "PLACEHOLDER") {
    title <- stats::setNames(nm = sp)
  }

  # Split by group (if applicable)
  if ("eoo" %in% which) {
    e <- split(ranges[["eoo"]], ranges[["eoo"]][[group]])
  } else {
    e <- NA
  }

  if ("iao" %in% which) {
    i <- split(ranges[["iao"]], ranges[["iao"]][[group]])
  } else {
    i <- NA
  }

  if (!is.null(points)) {
    points <- split(points, points[[group]])
  } else {
    points <- list(points)
  }

  # Get correct order of titles for the next section.
  if (!is.null(names(title))) {
    if ("eoo" %in% which) {
      title <- title[names(e)]
    } else {
      title <- title[names(i)]
    }
  }

  g <- purrr::pmap(
    list(e, i, points, title),
    \(e, i, points, title) {
      cosewic_plot_indiv(
        e,
        i,
        which,
        points,
        grid,
        map,
        iao_prop,
        title,
        crs,
        zoomin,
        tile_alpha,
        arrow_location,
        scale_location,
        verbose
      )
    }
  )

  if (length(g) == 1) {
    g <- g[[1]]
  }
  g
}


cosewic_plot_indiv <- function(
  e,
  a,
  which,
  points,
  grid,
  map,
  iao_prop,
  title,
  crs,
  zoomin,
  tile_alpha,
  arrow_location,
  scale_location,
  verbose
) {
  if ("iao" %in% which) {
    iao_val <- a$iao[1]
    size_a <- unique(a$grid_size_km)
    records <- paste0(
      a$n_records_total[1],
      " records (",
      a$min_record[1],
      "-",
      a$max_record[1],
      " records per ",
      size_a,
      "x",
      size_a,
      " km grid)\n",
      a$prop_include[1] * 100,
      "% of total records"
    )
    if (!is.null(grid)) {
      if (sf::st_crs(a) != sf::st_crs(grid)) {
        a <- sf::st_transform(a, sf::st_crs(grid))
        if (verbose) {
          message("Transforming IAO spatial data to grid CRS for summarizing")
        }
      }
      a <- sf::st_join(grid, a, left = FALSE) |> # Inner join
        dplyr::group_by(.data$grid_ca_id) |>
        dplyr::summarize(n_records = sum(.data$n_records))
      size_p <- grid$grid_size[1]
      caption <- paste0(
        records,
        "\nSummarized to display as ",
        size_p,
        "x",
        size_p,
        "km grids"
      )
    } else {
      caption <- records
    }

    if (iao_prop) {
      a <- dplyr::mutate(
        a,
        n_records = .data$n_records / max(.data$n_records, na.rm = TRUE)
      )
      leg_title <- "IAO\nProp. records"
    } else {
      leg_title <- "IAO\nNo. records"
    }
  } else {
    caption <- paste0(
      e$n_records_total[1],
      " records; ",
      e$prop_include[1] * 100,
      "% of total records"
    )
  }

  if ("iao" %in% which) {
    caption <- paste0(caption, "\n", paste("IAO:", format(iao_val)))
  }
  if ("eoo" %in% which) {
    caption <- paste0(
      caption,
      "\n",
      paste("EOO:", format(round(e$eoo[1], 2)))
    )
  }

  caption <- stringr::str_remove_all(caption, "\\[|\\]|\\^")

  g <- ggplot2::ggplot() +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.caption = ggplot2::element_text(lineheight = 1.25)) +
    ggplot2::ggtitle(title) +
    ggplot2::labs(caption = caption)

  if (!is.null(map)) {
    if (is.character(map) && map %in% rosm::osm.types()) {
      g <- g + ggspatial::annotation_map_tile(type = map, zoomin = zoomin)
    } else if (inherits(map, "sf")) {
      g <- g + ggplot2::geom_sf(data = map, fill = NA)
    } else {
      stop(
        "`map` must either be a polygon shape file or one of ",
        paste0(rosm::osm.types(), collapse = ","),
        call. = FALSE
      )
    }
  }

  if (!is.null(arrow_location)) {
    g <- g +
      ggspatial::annotation_north_arrow(
        style = ggspatial::north_arrow_fancy_orienteering,
        location = arrow_location
      )
  }
  if (!is.null(scale_location)) {
    g <- g +
      ggspatial::annotation_scale(style = "ticks", location = scale_location)
  }

  if ("eoo" %in% which) {
    g <- g +
      ggplot2::geom_sf(
        data = e,
        ggplot2::aes(colour = "EOO"),
        fill = NA,
        size = 1
      ) +
      ggplot2::scale_colour_manual(name = "", values = "grey60")
  }

  if ("iao" %in% which) {
    g <- g +
      ggplot2::geom_sf(
        data = a,
        alpha = tile_alpha,
        ggplot2::aes(fill = .data$n_records),
        colour = NA
      ) +
      ggplot2::scale_fill_viridis_c(name = leg_title)
  }

  if (!is.null(points)) {
    points <- prep_spatial(
      points,
      p = 1,
      extra = NULL,
      crs = if (is.null(crs)) sf::st_crs("EPSG:4326") else sf::st_crs(crs),
      check_projected = FALSE
    )
    g <- g + ggplot2::geom_sf(data = points)
  }

  if (!is.null(crs)) {
    if (is.character(map) && sf::st_crs(crs) != sf::st_crs("EPSG:3857")) {
      message(
        "'crs' is only applicable when not using map tiles. ",
        "Map tiles always use CRS of EPSG:3857."
      )
    }
    g <- suppressMessages(g + ggplot2::coord_sf(crs = crs))
  }

  g
}
