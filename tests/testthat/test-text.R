test_that("code_text finds codes and counts facets", {
  x <- code_text(c("Rocky tidepool, attached", "washed up on sandy beach", "", NA), seagrass_vocabulary)
  expect_true(x$tidepool[1] && x$rock[1] && x$attached[1])
  expect_true(x$drift[2] && x$sand[2])
  expect_equal(x$n_codes[3:4], c(0, 0))
  expect_equal(x$n_facets[1], 3)
})

test_that("tile_profiles pools texts and drops repeats", {
  txt <- c("rocky tidepool no. 1", "rocky tidepool no. 2", "sandy bay", "muddy slough")
  cd <- code_text(txt, seagrass_vocabulary)
  tp <- tile_profiles(cd, c("A", "A", "B", "B"), txt)
  expect_equal(tp$profiles$n, c(1, 2))
  expect_equal(tp$profiles$mud[tp$profiles$tile == "B"], 0.5)
})
