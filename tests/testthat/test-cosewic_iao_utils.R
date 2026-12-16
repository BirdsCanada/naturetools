expect_silent({
  b <- prep_spatial(bcch, p = 1, crs = "ESRI:102001")
  n <- prep_spatial(colony, p = 1, crs = "ESRI:102001")
})

test_that("iao_grid()", {
  # With points
  expect_silent(
    g1 <<- iao_grid(
      b,
      record = "record_id",
      buffer = 0,
      crs = "ESRI:102001",
      cell_size = 2
    )
  )
  expect_snapshot_value(g1, style = "json2")

  # With polygons
  expect_silent(
    g2 <<- iao_grid(
      n,
      record = "record_id",
      buffer = 0,
      crs = "ESRI:102001",
      cell_size = 2
    )
  )
  expect_snapshot_value(g2, style = "json2")
})


test_that("iao_counts()", {
  expect_silent(c1 <- iao_counts(b, "record_id", g1))
  expect_s3_class(c1, "data.frame")
  expect_named(c1, c("grid_id", "n_records"))
  # Expect all obs counted in grids
  expect_equal(nrow(b), sum(c1$n_records))

  expect_silent(c2 <- iao_counts(n, "record_id", g2))
  expect_s3_class(c2, "data.frame")
  expect_named(c2, c("grid_id", "n_records"))

  # Expect to count overlapping polygons on a grid cell
  expect_silent(c3 <- iao_counts(rbind(n, n), "record_id", g2))
  expect_true(all(c3$n_records == 2))
})
