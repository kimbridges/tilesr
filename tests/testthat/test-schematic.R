test_that("the schematic place is stable", {
  p <- schematic_points()
  expect_equal(nrow(p), 16)
  expect_identical(p, schematic_points())
  expect_setequal(levels(p$category), c("A", "B", "C"))
  d <- schematic_districts()
  expect_equal(sum(as.numeric(sf::st_area(d))), 1e6, tolerance = 1e-6)
})

test_that("a loess surface is smooth and stays in the frame", {
  s <- interpolate_surface(schematic_points(), "value", cell = 25, mask = schematic_frame(),
                           method = "loess", span = 0.9)
  r <- terra::minmax(s)
  expect_true(all(is.finite(r)))
  expect_gt(r[2], r[1])
})
