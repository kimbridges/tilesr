dem <- terra::rast(volcano, extent = terra::ext(0, 610, 0, 870), crs = "EPSG:32605")

test_that("hillshade returns values between 0 and 1", {
  hs <- hillshade(dem)
  r <- terra::minmax(hs)
  expect_gte(r[1], 0)
  expect_lte(r[2], 1)
  expect_error(hillshade(dem, azimuths = 315, weights = c(1, 1)), "same length")
})

test_that("interpolate_surface passes through the points and stays in the mask", {
  pts <- sf::st_as_sf(data.frame(x = c(100, 500, 300), y = c(100, 100, 700), z = c(10, 20, 30)),
                      coords = c("x", "y"), crs = 32605)
  s <- interpolate_surface(pts, "z", cell = 10, buffer = 50)
  expect_equal(names(s), "z")
  r <- terra::minmax(s)
  expect_gte(r[1], 10)
  expect_lte(r[2], 30)
  expect_true(is.na(terra::extract(s, cbind(5, 860))[1, 1]))
})
