sq <- function(x0, y0, s = 10) sf::st_polygon(list(rbind(c(x0, y0), c(x0 + s, y0), c(x0 + s, y0 + s), c(x0, y0 + s), c(x0, y0))))
areas <- sf::st_sf(id = c("A", "B", "C"), pop = c(100, 200, 50),
                   geometry = sf::st_sfc(sq(0, 0), sq(10, 0), sq(20, 0), crs = 32605))
pts <- sf::st_as_sf(data.frame(x = c(1, 2, 12, 35), y = c(1, 2, 5, 5), v = c(4, 6, 10, 99)),
                    coords = c("x", "y"), crs = 32605)

test_that("summarise_in_areas counts, summarizes and divides", {
  a <- summarise_in_areas(pts, areas, "v")
  expect_equal(a$n, c(2, 1, 0))
  expect_equal(a$stat, c(5, 10, NA))
  k <- summarise_in_areas(pts, areas, denominator = "pop", per = 100)
  expect_equal(k$stat, c(2, 1, 0))
  expect_equal(k$rate, c(2, 0.5, 0))
  expect_equal(summarise_in_areas(pts, areas, denominator = "area_km2")$denom, rep(1e-4, 3))
})

test_that("split_area_part splits off the piece holding the point", {
  two <- sf::st_sf(name = c("P", "Q"),
                   geometry = sf::st_sfc(sf::st_multipolygon(list(sq(0, 0), sq(50, 0))),
                                         sf::st_multipolygon(list(sq(20, 0))), crs = 32605))
  at <- sf::st_sfc(sf::st_point(c(55, 5)), crs = 32605)
  out <- split_area_part(two, "name", "P", at, "P2")
  expect_setequal(out$name, c("P", "Q", "P2"))
  expect_equal(as.numeric(sf::st_area(out[out$name == "P2", ])), 100)
  expect_error(split_area_part(two, "name", "Q", at, "Q2"), "single piece")
})

test_that("value_classes labels every class, even empty ones", {
  x <- value_classes(c(50, 120, 400), c(100, 150, 200, 300))
  expect_equal(levels(x), c("< 100", "100–150", "150–200", "200–300", "> 300"))
  expect_equal(as.character(x), c("< 100", "100–150", "> 300"))
})
