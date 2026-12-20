test_that("invented_areas keeps each point in its own group", {
  v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
  d <- invented_areas(v, "district")
  expect_s3_class(d, "sf")
  expect_setequal(d$area_name, unique(villages$district))
  j <- sf::st_join(v, d)
  expect_equal(nrow(j), nrow(villages))
  expect_true(all(j$district == j$area_name))
})

test_that("invented_terrain spans the range asked for and repeats with its seed", {
  v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
  a <- invented_terrain(v, cell = 200, low = 100, high = 300)
  r <- terra::global(a, range, na.rm = TRUE)
  expect_equal(unname(unlist(r)), c(100, 300), tolerance = 1e-6)
  b <- invented_terrain(v, cell = 200, low = 100, high = 300)
  expect_equal(terra::values(a), terra::values(b))
})
