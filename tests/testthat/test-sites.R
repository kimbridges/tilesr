test_that("records_to_sites keeps the smallest radius and the first year", {
  r <- data.frame(lon = c(-155.25, -155.2501, -155.3), lat = c(19.43, 19.4301, 19.5),
                  radius_m = c(100, 30, 8000), year = c(1990, 1950, 2001))
  s <- records_to_sites(r)
  expect_equal(nrow(s), 2)
  expect_equal(s$radius_m[s$n_rec == 2], 30)
  expect_equal(s$first[s$n_rec == 2], 1950)
  expect_equal(nrow(records_to_sites(r, max_radius = 5000)), 1)
})

test_that("the bundled lichen data load, and the rainfall grid is fetched, not shipped", {
  expect_true(all(c("coordinates", "georeferenced") %in% hawaii_lichens$layer))
  expect_error(hawaii_rainfall(cache = tempfile()), "isn't shipped")
})