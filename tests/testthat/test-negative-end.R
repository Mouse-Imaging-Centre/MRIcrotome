# a negative end counts back from the last slice, as in RMINC (#80)
test_that("a negative end counts back from the last slice", {
  v <- testVolumes()   # 20 x 24 x 28
  ss <- (sliceSeries(nrow = 1, ncol = 3, begin = 5, end = -5) %>% anatomy(v$anat, 0, 3000))$ssl[[1]]
  expect_equal(ss$slices, c(5, 12, 19))   # dimension 2 has 24 slices: end 19
  expect_equal(ss$end, -5)
  # carried over as a negative value: the same margin along dimension 1
  two <- sliceSeries(nrow = 1, ncol = 3, begin = 5, end = -5) %>% anatomy(v$anat, 0, 3000) %>%
    sliceSeries(dimension = 1) %>% anatomy()
  expect_equal(two$ssl[[2]]$slices, c(5, 10, 15))   # 20 slices: end 15
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = -30) %>% anatomy(v$anat),
               "Check 'begin' and 'end'")
})

test_that("begin = 11, end = -10 leaves out 10 slices at each side", {
  ss <- (sliceSeries(nrow = 1, ncol = 2, begin = 11, end = -10) %>%
           anatomy(exampleVolumes()$anatomy, 30, 95))$ssl[[1]]
  expect_equal(ss$slices, c(11, 107))   # 117 slices: 1-10 and 108-117 are left out
})

test_that("negative end handles boundary, reverse order, and invalid inputs", {
  v <- testVolumes()   # 20 x 24 x 28; dimension 2 has 24 slices
  # end = -1 stops one slice before the last (slice 23)
  ss1 <- (sliceSeries(nrow = 1, ncol = 2, begin = 1, end = -1) %>% anatomy(v$anat, 0, 3000))$ssl[[1]]
  expect_equal(ss1$slices, c(1, 23))
  # begin > resolved end produces reverse slice order
  rev_ss <- (sliceSeries(nrow = 1, ncol = 3, begin = 20, end = -10) %>% anatomy(v$anat, 0, 3000))$ssl[[1]]
  expect_equal(rev_ss$slices, c(20, 17, 14))
  # end = -d resolves to 0 -> error; end = 0 -> error
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = -24) %>% anatomy(v$anat),
               "Not valid: 0. Check 'begin' and 'end'")
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = 0) %>% anatomy(v$anat),
               "Not valid: 0. Check 'begin' and 'end'")
  # single-slice series (nrow = 1, ncol = 1) still validates resolved end
  expect_error(sliceSeries(nrow = 1, ncol = 1, begin = 5, end = -100) %>% anatomy(v$anat),
               "Check 'begin' and 'end'")
  expect_error(sliceSeries(nrow = 1, ncol = 1, begin = 5, end = -24) %>% anatomy(v$anat),
               "Not valid: 0. Check 'begin' and 'end'")
  # invalid types / non-finite / length != 1
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = NA) %>% anatomy(v$anat),
               "'end' must be one whole number")
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = NaN) %>% anatomy(v$anat),
               "'end' must be one whole number")
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = Inf) %>% anatomy(v$anat),
               "'end' must be one whole number")
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = "-5") %>% anatomy(v$anat),
               "'end' must be one whole number")
  expect_error(sliceSeries(nrow = 1, ncol = 2, begin = 1, end = c(-1, -2)) %>% anatomy(v$anat),
               "'end' must be one whole number")
})
