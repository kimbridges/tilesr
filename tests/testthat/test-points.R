test_that("match_places takes the most trusted gazetteer first", {
  recs <- data.frame(city = c("Hilo", "Kona", "Nowhere"), st = "HI")
  gz <- list(mine = data.frame(name = c("Kona", "Hilo"), region = "HI", lon = c(1, 2), lat = 0),
             big  = data.frame(name = "Hilo", region = "hi", lon = 99, lat = 0))
  m <- match_places(recs, "city", "st", gz)
  expect_equal(m$lon, c(2, 1, NA))
  expect_equal(m$source, c("mine", "mine", NA))
  expect_equal(attr(m, "placed"), 2 / 3)
})

test_that("check_points_in_areas sorts inside, near and wrong", {
  d <- schematic_districts()
  p <- sf::st_as_sf(data.frame(x = c(100, 100, 1003, 100), y = c(100, 100, 100, 100),
                               claimed = c("SW", "NE", "SE", "XX")), coords = c("x", "y"), crs = 32605)
  out <- check_points_in_areas(p, "claimed", d, "district", tolerance = 10)
  expect_equal(out$check, c("inside", "wrong", "near", NA))
})

test_that("records_per counts units with more than one record", {
  r <- records_per(c(1, 1, 2, 3, 3, 3))
  expect_equal(r$units, 3)
  expect_equal(r$share_multi, 2 / 3)
})
