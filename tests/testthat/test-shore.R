ln <- sf::st_sf(geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(10000, 0))), crs = 32605))
pl <- sf::st_as_sf(data.frame(town = c("West", "East", "Far"), x = c(1000, 8000, 5000), y = c(300, 300, 9000)),
                   coords = c("x", "y"), crs = 32605)

test_that("tiles_along_line splits the line halfway along it", {
  tl <- tiles_along_line(ln, pl, "town", step = 100)
  expect_equal(tl$places_kept$town, c("West", "East"))
  expect_equal(sum(tl$places_kept$line_km), 10, tolerance = 1e-6)
  expect_equal(tl$places_kept$line_km[1], 4.5, tolerance = 0.11)
})

test_that("share_in_tiles splits a record whose circle spans two tiles", {
  tl <- tiles_along_line(ln, pl, "town", step = 100)
  rec <- sf::st_transform(sf::st_as_sf(data.frame(x = c(4500, 500), y = c(50, 50)), coords = c("x", "y"), crs = 32605), 4326)
  s <- share_in_tiles(rec, tl, radius = 1000, min_radius = 10)
  expect_equal(sum(s), 2)
  expect_gt(s[2], 0.4)
})

test_that("compare_to_expected flags a clear excess", {
  v <- compare_to_expected(c(60, 5, 5, 5, 5), rep(1, 5))
  expect_equal(v$verdict[1], "more")
  expect_equal(sum(v$expected), 80)
})
