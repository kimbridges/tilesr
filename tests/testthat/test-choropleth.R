test_that("quantile_classes makes about equal classes", {
  q <- quantile_classes(1:100, 5)
  expect_equal(as.numeric(table(q)), rep(20, 5))
})

test_that("sum_into_areas sums points and uses an area's own land when given", {
  d <- schematic_districts()
  p <- schematic_points(); p$pop <- 10; p$land <- 0.01
  s <- sum_into_areas(p, list(A = d), "pop", land = "land")
  expect_equal(sum(s$A$total), 160)
  expect_equal(sum(s$A$km2), 0.16)
  d$area_km2 <- 1
  s2 <- sum_into_areas(p, list(A = d), "pop", land = "land")
  expect_equal(s2$A$km2, rep(1, 4))
})
