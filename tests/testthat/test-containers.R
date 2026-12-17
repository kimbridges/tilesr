test_that("hex_tiles covers the frame", {
  h <- hex_tiles(schematic_frame(), 200)
  expect_equal(sum(h$area_km2), 1, tolerance = 1e-6)
})

test_that("network_tiles assigns along the network", {
  ln <- sf::st_sf(geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(10, 0))), sf::st_linestring(rbind(c(5, 0), c(5, 5)))))
  net <- street_network(ln, max_segment = 0.5)
  src <- sf::st_as_sf(data.frame(x = c(0, 10), y = 0), coords = c("x", "y"))
  pts <- sf::st_as_sf(data.frame(x = c(1, 9, 5), y = c(0, 0, 4.9)), coords = c("x", "y"))
  nt <- network_tiles(src, net, pts)
  expect_equal(nt$points$source[1:2], c(1, 2))
  expect_equal(sum(nt$length), 15, tolerance = 1e-6)
})

test_that("dissimilarity_null puts a concentrated count beyond chance", {
  d <- dissimilarity_null(c(100, 0, 0, 0, 0), rep(1, 5))
  expect_gt(d["observed"], d["null_q99"])
})
