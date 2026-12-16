# Create dummy colony polygons for demonstrating `cosewic_ranges()` and `cosewic_plot()` on polygon data.

# fmt:skip
polygon1 <- matrix(
  c(
    -13700000, 6300000,
    -13699500, 6299800,
    -13698900, 6300200,
    -13699100, 6300900,
    -13699700, 6301200,
    -13700100, 6300700,
    -13700000, 6300000
  ),
  ncol = 2,
  byrow = TRUE
)

# fmt:skip
polygon2 <- matrix(
  c(
    -13690000, 6310000,
    -13689500, 6309700,
    -13688600, 6309900,
    -13688900, 6310400,
    -13688400, 6310900,
    -13689300, 6311300,
    -13689800, 6310800,
    -13690200, 6310500,
    -13690000, 6310000
  ),
  ncol = 2,
  byrow = TRUE
)

colony <- sf::st_sf(
  species_id = c("species_a", "species_a"),
  record_id = c("a1", "a1"),
  site_name = c("Dummy Island", "Dummy Rocks"),
  n_pairs = c(100, 250),
  survey_year = c(2024, 2025),
  geometry = sf::st_sfc(
    sf::st_polygon(list(polygon1)),
    sf::st_polygon(list(polygon2)),
    crs = 3857
  )
)

usethis::use_data(colony, overwrite = TRUE)

#plot(colony, max.plot = 1)
