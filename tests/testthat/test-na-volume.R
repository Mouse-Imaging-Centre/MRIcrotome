# a volume with only NA or non-finite values (#46 item 2.5)
test_that("a volume with no finite values asks for low and high, and draws nothing with them", {
  v <- testVolumes()
  pdf(NULL); on.exit(dev.off())
  na <- array(NA_real_, dim(v$anat))
  inf <- array(Inf, dim(v$anat))
  base <- sliceSeries(nrow = 1, ncol = 2) %>% anatomy(v$anat, 0, 3000)
  expect_error(base %>% overlay(na), "no finite values. Give 'low' and 'high'")
  expect_error(base %>% overlay(na, low = 2), "no finite values")
  expect_error(base %>% overlay(inf), "no finite values. Give 'low' and 'high'")
  expect_error(base %>% overlay(inf, low = 2), "no finite values")
  # e.g. a thresholded statistics map in which no voxel survives
  ssm <- base %>% overlay(na, low = 2, high = 5) %>% legend("t")
  expect_no_error(draw(ssm))
  ss <- ssm$ssl[[1]]
  expect_true(all(is.na(as.vector(ss[[ss$order[[2]]]][[1]][[1]]$raster))))
})
