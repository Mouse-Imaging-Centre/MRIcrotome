# Visual regression tests: each figure is drawn to an SVG and compared with
# the snapshot in _snaps/visual/ (see helper-visual.R). When a change moves
# pixels on purpose, check the new figures with testthat::snapshot_review()
# and accept them.

v <- exampleVolumes()

test_that("column layout: anatomy, symmetric overlay and legend", {
  expect_figure("column-overlay-legend", function() {
    sliceSeries(nrow = 2, ncol = 3, begin = 32, end = 90) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
      legend("t-statistics") %>%
      draw()
  })
})

test_that("row layout: two series with titles", {
  expect_figure("row-titles", function() {
    sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      addtitle("Anatomy") %>%
      sliceSeries() %>%
      anatomy() %>%
      overlay(v$stats, low = 3, high = 8) %>%
      addtitle("Stats", side = "left") %>%
      legend("t") %>%
      draw(layout = "row")
  })
})

test_that("contours by level and by label, with legends", {
  expect_figure("contours", function() {
    sliceSeries(nrow = 1, ncol = 3, begin = 40, end = 80) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      contours(v$anatomy, levels = c(45, 70), col = c("green", "red"), name = "c1") %>%
      legend("intensity") %>%
      contours(v$labels, labels = 2, col = "magenta", name = "c2") %>%
      draw()
  })
})

test_that("slice indicators", {
  expect_figure("anatomy-slice-indicator", function() {
    sliceSeries(nrow = 1, ncol = 3, begin = 38, end = 84) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
      anatomySliceIndicator(v$anatomy, 30, 95) %>%
      draw()
  })
  expect_figure("contour-slice-indicator", function() {
    sliceSeries(nrow = 1, ncol = 3, begin = 24, end = 54, dimension = 3) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      contourSliceIndicator(v$anatomy, levels = 55, lineColour = "blue") %>%
      draw()
  })
})

test_that("rotated and mirrored series", {
  expect_figure("rotate-flip", function() {
    sliceSeries(nrow = 1, ncol = 3, begin = 38, end = 84) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      contours(v$labels, labels = 2, col = "magenta") %>%
      addtitle("none") %>%
      sliceSeries(rotate = 90) %>%
      anatomy() %>%
      contours(v$labels, labels = 2, col = "magenta") %>%
      addtitle("rotate = 90") %>%
      sliceSeries(rotate = 0, flip = "horizontal") %>%
      anatomy() %>%
      contours(v$labels, labels = 2, col = "magenta") %>%
      addtitle("flip") %>%
      draw(layout = "row")
  })
})

test_that("voxels that are not square", {
  expect_figure("voxel-size", function() {
    sliceSeries(nrow = 1, ncol = 3, begin = 38, end = 84, voxelSize = c(1, 1, 2)) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      contours(v$labels, labels = 2, col = "magenta") %>%
      anatomySliceIndicator(v$anatomy, 30, 95) %>%
      draw()
  })
})

test_that("transparent thresholding: single-volume with contour and 1D legend", {
  expect_figure("transparent-threshold", function() {
    sliceSeries(nrow = 2, ncol = 3, dimension = 3, begin = 22, end = 56) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      overlay(v$stats, high = 8, symmetric = TRUE, threshold = 3.5) %>%
      legend("t-statistics") %>%
      contours(abs(v$stats), levels = 3.5, col = "black", lwd = 1) %>%
      draw()
  })
})

test_that("transparent thresholding: dual-coding with 2D legend", {
  expect_figure("transparent-threshold-dual", function() {
    sliceSeries(nrow = 2, ncol = 3, dimension = 3, begin = 22, end = 56) %>%
      anatomy(v$anatomy, low = 30, high = 95) %>%
      overlay(v$effect, high = 1, symmetric = TRUE,
              threshold = 3.5, thresholdVolume = v$stats) %>%
      legend("T2w slope (/mo)", thresholdDescription = "|t|") %>%
      contours(abs(v$stats), levels = 3.5, col = "black", lwd = 1) %>%
      draw()
  })
})
