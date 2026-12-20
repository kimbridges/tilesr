test_that("utm_crs picks the right zone and hemisphere", {
  hnl <- sf::st_sfc(sf::st_point(c(-157.86, 21.31)), crs = 4326)
  expect_equal(utm_crs(hnl)$epsg, 32604L)
  akl <- sf::st_sfc(sf::st_point(c(174.76, -36.85)), crs = 4326)
  expect_equal(utm_crs(akl)$epsg, 32760L)
})

test_that("study_hull refuses longitude and latitude", {
  v <- sf::st_as_sf(hawaii_places[1:20, ], coords = c("lon", "lat"), crs = 4326)
  expect_error(study_hull(v), "longitude and latitude")
  h <- study_hull(sf::st_transform(v, utm_crs(v)), 1000)
  expect_s3_class(h, "sfc")
})
