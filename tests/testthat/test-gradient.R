test_that("zone_spill finds the main zone and the share outside it", {
  pr <- data.frame(species = rep(c("a", "b"), each = 4), pos = rep(1:4, 2), abundance = c(1, 1, 0, 0, 0, 1, 1, 1))
  z <- zone_spill(pr, data.frame(zone = c("I", "II"), from = c(0, 2.5), to = c(2.5, 5)))
  expect_equal(z$outside[z$species == "a"], 0)
  expect_equal(z$main_zone[z$species == "b"], "II")
  expect_equal(z$outside[z$species == "b"], 1 / 3)
})

test_that("assign_nearest respects the classes in `within`", {
  r <- terra::rast(nrows = 1, ncols = 10, xmin = 0, xmax = 10, ymin = 0, ymax = 1)
  p <- data.frame(x = c(1.5, 8.5), y = 0.5, v = 1:2)
  expect_equal(terra::values(assign_nearest(r, p, "v"))[, 1], rep(1:2, each = 5))
  w <- terra::setValues(r, rep(1:2, c(8, 2)))
  expect_equal(terra::values(assign_nearest(r, p, "v", within = w))[, 1], rep(1:2, c(8, 2)))
  ca <- class_agreement(assign_nearest(r, p, "v"), assign_nearest(r, p, "v", within = w), tolerance = 0.5)
  expect_equal(ca$agreement, 0.7)
})
