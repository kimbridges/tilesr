test_that("tiles cover the frame, one per point, and pair edges are found", {
  p <- data.frame(point = paste0("p", 1:9),
                  x = c(1.4, 3.8, 2.1, 1.2, 3.6, 6.3, 5.6, 8.4, 7.6),
                  y = c(1.8, 1.3, 4.6, 7.9, 6.4, 7.2, 4.1, 5.6, 2.1),
                  label = c("A", "A", "A", "B", "B", "B", "C", "C", "C"))
  tb <- tile_labeled_points(p, name = "point", frame = c(0, 10, 0, 10))
  expect_equal(nrow(tb$tiles), 9)
  expect_equal(sum(tb$tiles$area), 100, tolerance = 1e-8)
  expect_true(all(sf::st_within(tb$points, tb$tiles, sparse = FALSE)[cbind(1:9, 1:9)]))
  expect_equal(nrow(tb$regions), 3)
  f <- fig_tile_basics(p, name = "point", frame = c(0, 10, 0, 10), pair = c("p3", "p5"))
  expect_s3_class(f, "patchwork")
  expect_error(fig_tile_basics(p, name = "point", frame = c(0, 10, 0, 10), pair = c("p1", "p9")), "not neighbors")
})
