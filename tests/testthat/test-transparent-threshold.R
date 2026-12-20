# Transparent thresholding tests (Taylor et al., 2025, PMC12036441)

extractAlphaByte <- function(hex) {
  out <- rep(NA_integer_, length(hex))
  ok <- !is.na(hex)
  out[ok] <- as.integer(strtoi(substr(hex[ok], 8L, 9L), base = 16L))
  out
}

extractRgbHex <- function(hex) {
  out <- rep(NA_character_, length(hex))
  ok <- !is.na(hex)
  out[ok] <- substr(hex[ok], 1L, 7L)
  out
}

getOverlayGrobs <- function(ssm, layerIndex = 2L, sliceIndex = 1L) {
  ss <- ssm$ssl[[1]]
  ss[[ss$order[[layerIndex]]]][[sliceIndex]]
}

test_that("backward compatibility and fade warning when threshold is NULL", {
  v <- testVolumes()
  base <- sliceSeries(nrow = 1, ncol = 1, slices = 10) %>%
    anatomy(v$anat, 0, 3000)

  # Default fade = "quadratic" with threshold = NULL gives no warning and keeps
  # legacy two-grob symmetric rendering
  expect_no_warning(
    ssm1 <- base %>% overlay(v$stats, low = 2, high = 5, symmetric = TRUE)
  )
  expect_no_warning(
    ssm2 <- base %>% overlay(v$stats, low = 2, high = 5, symmetric = TRUE,
                             fade = "quadratic")
  )
  expect_length(getOverlayGrobs(ssm1), 2L)
  expect_identical(
    as.matrix(getOverlayGrobs(ssm1)[[1]]$raster),
    as.matrix(getOverlayGrobs(ssm2)[[1]]$raster)
  )
  expect_null(ssm1$ssl[[1]]$legendInfo[[ssm1$ssl[[1]]$order[[2]]]]$threshold)

  # Non-default fade with threshold = NULL emits a warning
  expect_warning(
    base %>% overlay(v$stats, low = 2, high = 5, fade = "linear"),
    "'fade' is ignored when 'threshold' is NULL"
  )
  expect_warning(
    base %>% overlay(v$stats, low = 2, high = 5, fade = 3),
    "'fade' is ignored when 'threshold' is NULL"
  )
  expect_warning(
    base %>% overlay(v$stats, low = 2, high = 5, fade = function(u) u),
    "'fade' is ignored when 'threshold' is NULL"
  )
})

test_that("threshold, thresholdVolume, fade, alpha and volume inputs are validated", {
  v <- testVolumes()
  base <- sliceSeries(nrow = 1, ncol = 1, slices = 10) %>%
    anatomy(v$anat, 0, 3000)

  # thresholdVolume requires threshold
  expect_error(
    base %>% overlay(v$stats, thresholdVolume = v$stats),
    "'threshold' must be specified"
  )

  # Invalid threshold values
  for (badT in list(0, -1, NA_real_, NaN, Inf, "3", TRUE, numeric(0),
                    c(1, 2, 3), c(-1, 3), c(3, 1), c(0, 0), c(1, Inf), c(NA, 3))) {
    expect_error(base %>% overlay(v$stats, threshold = badT))
  }

  # Invalid thresholdVolume
  expect_error(base %>% overlay(v$stats, threshold = 3, thresholdVolume = "file.mnc"),
               "3D array")
  expect_error(base %>% overlay(v$stats, threshold = 3, thresholdVolume = matrix(1, 4, 4)),
               "3D array")
  expect_error(base %>% overlay(v$stats, threshold = 3,
                                thresholdVolume = array("a", dim(v$stats))),
               "numeric 3D array")
  expect_error(base %>% overlay(v$stats, threshold = 3,
                                thresholdVolume = array(TRUE, dim(v$stats))),
               "numeric 3D array")
  expect_error(base %>% overlay(v$stats, threshold = 3,
                                thresholdVolume = array(1, c(5, 5, 5))),
               "same dimensions")

  # Character colour volume: forbidden without thresholdVolume, allowed with it
  hexVol <- array("#FF0000", dim(v$stats))
  expect_error(base %>% overlay(hexVol, threshold = 3),
               "without a numeric 'thresholdVolume'")
  expect_no_error(base %>% overlay(hexVol, threshold = 3, thresholdVolume = v$stats))

  # Invalid fade values
  for (badF in list("cubic", "", NA_character_, 0, -2, NA_real_, Inf, c(1, 2),
                    NULL, TRUE,
                    function(u) 0.5,                       # wrong length
                    function(u) as.character(u),           # non-numeric
                    function(u) rep(NA_real_, length(u)),  # NA
                    function(u) u + 0.5,                   # > 1
                    function(u) u - 0.5)) {                # < 0
    expect_error(base %>% overlay(v$stats, high = 6, threshold = 3, fade = badF))
  }

  # Custom fade that passes probe c(0, 0.5, 1) but fails on a real slice value
  trickyFade <- function(u) ifelse(u > 0.2 & u < 0.4, 1.5, u)
  vol <- array(0, c(4, 4, 4))
  vol[1, 1, 1] <- 1   # u = 1/4 = 0.25 -> triggers trickyFade -> 1.5
  expect_error(
    sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
      overlay(vol, high = 6, threshold = 4, fade = trickyFade),
    "numeric values in \\[0, 1\\]"
  )

  # Invalid alpha ceiling
  for (badA in list(-0.1, 1.1, NA_real_, NaN, Inf, c(0.5, 0.5), "0.5")) {
    expect_error(base %>% overlay(v$stats, high = 6, threshold = 3, alpha = badA),
                 "between 0 and 1")
  }
  expect_no_error(base %>% overlay(v$stats, high = 6, threshold = 3, alpha = 0))
  expect_no_error(base %>% overlay(v$stats, high = 6, threshold = 3, alpha = 0.5))
  expect_no_error(base %>% overlay(v$stats, high = 6, threshold = 3, alpha = 1))
})

test_that("per-voxel RGBA fade math is exact for quadratic, linear, exponent, custom, range and hard step", {
  # Construct a small 3D array with exact values on slice 2 (dim 2)
  # RMINC_flip_image = FALSE keeps matrix indexing direct after transpose
  oldOpt <- options(RMINC_flip_image = FALSE)
  on.exit(options(oldOpt), add = TRUE)

  vol <- array(0, c(6, 2, 2))
  vals <- c(0, 1, 2, 3, 4, 6)
  vol[, 1, 1] <- vals
  vol[, 1, 2] <- -vals

  getRow <- function(ssm, zCol = 1L) {
    g <- getOverlayGrobs(ssm, layerIndex = 1L, sliceIndex = 1L)
    expect_length(g, 1L)   # single RGBA rasterGrob even for symmetric = TRUE
    # raster is transposed (ncol x nrow = z x x)
    as.matrix(g[[1]]$raster)[zCol, ]
  }

  # Quadratic fade (default), symmetric = TRUE, threshold = 4
  ssmQuad <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = 4,
            col = c("#FF0000", "#FFFF00"), rCol = c("#0000FF", "#00FFFF"))
  posRow <- getRow(ssmQuad, 1L)
  negRow <- getRow(ssmQuad, 2L)
  expectedQuadAlpha <- as.integer(floor(255 * c(0, (1/4)^2, (2/4)^2, (3/4)^2, 1, 1)))
  expect_equal(extractAlphaByte(posRow), expectedQuadAlpha)
  expect_equal(extractAlphaByte(negRow), expectedQuadAlpha)
  # w == 0 keeps palette RGB with alpha 00 (not NA)
  expect_equal(posRow[1], "#FF000000")
  expect_equal(extractRgbHex(posRow[6]), "#FFFF00")
  expect_equal(extractRgbHex(negRow[6]), "#00FFFF")

  # Linear fade
  ssmLin <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = 4, fade = "linear")
  expect_equal(extractAlphaByte(getRow(ssmLin, 1L)),
               as.integer(floor(255 * c(0, 0.25, 0.5, 0.75, 1, 1))))

  # Numeric exponent fade = 3
  ssmCub <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = 4, fade = 3)
  expect_equal(extractAlphaByte(getRow(ssmCub, 1L)),
               as.integer(floor(255 * c(0, (1/4)^3, (2/4)^3, (3/4)^3, 1, 1))))

  # Custom function fade
  ssmFn <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = 4,
            fade = function(u) sqrt(u))
  expect_equal(extractAlphaByte(getRow(ssmFn, 1L)),
               as.integer(floor(255 * c(0, sqrt(0.25), sqrt(0.5), sqrt(0.75), 1, 1))))

  # Length-2 threshold c(1, 3) with linear fade
  ssmRange <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = c(1, 3), fade = "linear")
  expect_equal(extractAlphaByte(getRow(ssmRange, 1L)),
               as.integer(floor(255 * c(0, 0, 0.5, 1, 1, 1))))

  # Hard step c(3, 3)
  ssmStep <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = c(3, 3))
  expect_equal(extractAlphaByte(getRow(ssmStep, 1L)),
               c(0L, 0L, 0L, 255L, 255L, 255L))

  # Alpha ceiling multiplies per-voxel alpha and preserves palette alpha
  ssmCeil <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = TRUE, threshold = 4,
            fade = "linear", alpha = 0.5)
  expect_equal(extractAlphaByte(getRow(ssmCeil, 1L)),
               as.integer(floor(255 * c(0, 0.25, 0.5, 0.75, 1, 1) * 0.5)))

  ssmPalAlpha <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = FALSE, threshold = 4,
            fade = "linear", col = "#FF000080")
  expect_equal(extractAlphaByte(getRow(ssmPalAlpha, 1L)),
               as.integer(floor(128 * c(0, 0.25, 0.5, 0.75, 1, 1))))
})

test_that("NA and non-finite voxels become NA_character_ in single and dual-coding modes", {
  oldOpt <- options(RMINC_flip_image = FALSE)
  on.exit(options(oldOpt), add = TRUE)

  vol <- array(4, c(5, 2, 2))
  vol[1, 1, 1] <- NA_real_
  vol[2, 1, 1] <- NaN
  vol[3, 1, 1] <- Inf
  vol[4, 1, 1] <- -Inf

  ssm1 <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = FALSE, threshold = 3)
  row1 <- as.matrix(getOverlayGrobs(ssm1, 1L, 1L)[[1]]$raster)[1, ]
  expect_true(all(is.na(row1[1:4])))
  expect_equal(extractAlphaByte(row1[5]), 255L)

  # Non-finite in thresholdVolume also yields NA_character_
  valVol <- array(4, c(5, 2, 2))
  ssm2 <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(valVol, low = 0, high = 6, threshold = 3, thresholdVolume = vol)
  row2 <- as.matrix(getOverlayGrobs(ssm2, 1L, 1L)[[1]]$raster)[1, ]
  expect_true(all(is.na(row2[1:4])))
  expect_equal(extractAlphaByte(row2[5]), 255L)
})

test_that("sign handling, underTransparent clamping, and dual-coding work as specified", {
  oldOpt <- options(RMINC_flip_image = FALSE)
  on.exit(options(oldOpt), add = TRUE)

  vol <- array(0, c(4, 2, 2))
  vol[, 1, 1] <- c(-4, -2, 2, 4)

  rowAlpha <- function(ssm) {
    extractAlphaByte(as.matrix(getOverlayGrobs(ssm, 1L, 1L)[[1]]$raster)[1, ])
  }

  # Positive one-sided: negative values get magnitude 0 -> alpha 0
  ssmPos <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = 6, symmetric = FALSE, threshold = 4, fade = "linear")
  expect_equal(rowAlpha(ssmPos), c(0L, 0L, 127L, 255L))

  # Diverging (low < 0 < high): uses abs(volume)
  ssmDiv <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = -6, high = 6, symmetric = FALSE, threshold = 4, fade = "linear")
  expect_equal(rowAlpha(ssmDiv), c(255L, 127L, 127L, 255L))

  # Negative one-sided: both normal [-6, 0] and inverted [0, -6] / [-2, -6]
  ssmNeg1 <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = -6, high = 0, symmetric = FALSE, threshold = 4, fade = "linear")
  expect_equal(rowAlpha(ssmNeg1), c(255L, 127L, 0L, 0L))

  ssmNeg2 <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = 0, high = -6, symmetric = FALSE, threshold = 4, fade = "linear")
  expect_equal(rowAlpha(ssmNeg2), c(255L, 127L, 0L, 0L))

  ssmNeg3 <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vol, low = -2, high = -6, symmetric = FALSE, threshold = 4, fade = "linear")
  expect_equal(rowAlpha(ssmNeg3), c(255L, 127L, 0L, 0L))

  # underTransparent rule (Q14): values below low clamp to col[1] and fade by opacity
  vSmall <- array(0, c(3, 2, 2))
  vSmall[, 1, 1] <- c(0.5, 1.5, 4)
  ssmClamp <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(vSmall, low = 2, high = 6, symmetric = TRUE, threshold = 3,
            fade = "linear", col = c("#FF0000", "#FFFF00"),
            underTransparent = TRUE)
  rClamp <- as.matrix(getOverlayGrobs(ssmClamp, 1L, 1L)[[1]]$raster)[1, ]
  expect_equal(extractRgbHex(rClamp[1:2]), c("#FF0000", "#FF0000"))
  expect_equal(extractAlphaByte(rClamp), as.integer(floor(255 * c(0.5 / 3, 1.5 / 3, 1))))

  # Dual-coding: always uses abs(thresholdVolume) and clamps volume < low
  eff <- array(0.1, c(4, 2, 2))
  stat <- array(0, c(4, 2, 2))
  stat[, 1, 1] <- c(-4, -2, 0, 4)
  ssmDual <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(eff, low = 0.5, high = 1.0, symmetric = FALSE, threshold = 4,
            thresholdVolume = stat, fade = "linear",
            col = c("#00AA00", "#FFFF00"))
  rDual <- as.matrix(getOverlayGrobs(ssmDual, 1L, 1L)[[1]]$raster)[1, ]
  expect_equal(extractRgbHex(rDual), rep("#00AA00", 4))
  expect_equal(extractAlphaByte(rDual), c(255L, 127L, 0L, 255L))

  # Character volume with thresholdVolume fades named/hex colours and preserves NA/transparent
  hexVol <- array(c("red", "#0000FF", NA_character_, "transparent"), c(4, 2, 2))
  stat2 <- array(2, c(4, 2, 2))
  ssmHex <- sliceSeries(nrow = 1, ncol = 1, slices = 1) %>%
    overlay(hexVol, threshold = 4, thresholdVolume = stat2, fade = "linear")
  rHex <- as.matrix(getOverlayGrobs(ssmHex, 1L, 1L)[[1]]$raster)[1, ]
  expect_equal(rHex[1], "#FF00007F")
  expect_equal(rHex[2], "#0000FF7F")
  expect_true(is.na(rHex[3]))
  expect_equal(extractAlphaByte(rHex[4]), 0L)
})

test_that("range defaults, null maps, and range-vs-threshold checks work", {
  v <- testVolumes()
  base <- sliceSeries(nrow = 1, ncol = 1, slices = 10) %>%
    anatomy(v$anat, 0, 3000)

  # Single-volume defaults low = 0 and high = max(q98, t_high)
  ssmDef <- base %>% overlay(v$stats, symmetric = TRUE, threshold = 3)
  li <- ssmDef$ssl[[1]]$legendInfo[[ssmDef$ssl[[1]]$order[[2]]]]
  expect_equal(li$low, 0)
  expect_gte(li$high, 3)

  # Null map (max(|vol|) < threshold) and all-zero map: high = t_high, no warning
  nullVol <- array(0.5, dim(v$stats))
  zeroVol <- array(0, dim(v$stats))
  expect_no_warning(ssmNull <- base %>% overlay(nullVol, symmetric = TRUE, threshold = 3))
  expect_equal(ssmNull$ssl[[1]]$legendInfo[[ssmNull$ssl[[1]]$order[[2]]]]$high, 3)
  expect_no_warning(ssmZero <- base %>% overlay(zeroVol, symmetric = TRUE, threshold = 3))
  expect_equal(ssmZero$ssl[[1]]$legendInfo[[ssmZero$ssl[[1]]$order[[2]]]]$high, 3)
  expect_no_warning(ssmZeroPos <- base %>% overlay(zeroVol, symmetric = FALSE, threshold = 3))
  expect_equal(ssmZeroPos$ssl[[1]]$legendInfo[[ssmZeroPos$ssl[[1]]$order[[2]]]]$high, 3)

  # Explicit high < t_high errors in single-volume mode
  expect_error(base %>% overlay(v$stats, high = 2, symmetric = TRUE, threshold = 3),
               "upper threshold")
  expect_error(base %>% overlay(v$stats, low = 0, high = 2, symmetric = FALSE, threshold = 3),
               "upper threshold")
  expect_error(base %>% overlay(v$stats, low = -2, high = 2, symmetric = FALSE, threshold = 3),
               "upper threshold")
  expect_error(base %>% overlay(v$stats, low = -2, high = 0, symmetric = FALSE, threshold = 3),
               "upper threshold")
  expect_error(base %>% overlay(v$stats, low = 0, high = -2, symmetric = FALSE, threshold = 3),
               "upper threshold")

  # Explicit low < 0 errors when symmetric = TRUE
  expect_error(base %>% overlay(v$stats, low = -1, high = 6, symmetric = TRUE, threshold = 3),
               "must be >= 0")

  # Dual-coding allows high < threshold (different units!) and defaults low = 0 if symmetric
  effect <- v$stats * 0.1
  expect_no_error(
    ssmDual <- base %>% overlay(effect, high = 0.5, symmetric = TRUE,
                                threshold = 3, thresholdVolume = v$stats)
  )
  liDual <- ssmDual$ssl[[1]]$legendInfo[[ssmDual$ssl[[1]]$order[[2]]]]
  expect_equal(liDual$low, 0)
  expect_equal(liDual$high, 0.5)
  expect_true(liDual$dualCoded)

  # All-NA volume with explicit range succeeds; without range errors cleanly
  naVol <- array(NA_real_, dim(v$stats))
  expect_error(base %>% overlay(naVol, symmetric = TRUE, threshold = 3), "no finite values")
  expect_no_error(ssmNa <- base %>% overlay(naVol, low = 0, high = 6,
                                            symmetric = TRUE, threshold = 3))
  expect_true(all(is.na(as.vector(getOverlayGrobs(ssmNa)[[1]]$raster))))
})

test_that("rotate, flip, and RMINC_flip_image keep volume and thresholdVolume aligned", {
  vol <- array(0, c(6, 4, 8))
  tv <- array(0, c(6, 4, 8))
  vol[2, 2, 7] <- 5
  tv[2, 2, 7] <- 5

  for (rot in c(0, 90, 180, 270)) {
    for (fl in c("none", "horizontal", "vertical")) {
      ssm <- sliceSeries(nrow = 1, ncol = 1, slices = 2, rotate = rot, flip = fl) %>%
        overlay(vol, low = 0, high = 5, threshold = 3, thresholdVolume = tv)
      mat <- as.matrix(getOverlayGrobs(ssm, 1L, 1L)[[1]]$raster)
      # Exactly one opaque voxel should exist at the aligned position
      expect_equal(sum(extractAlphaByte(as.vector(mat)) == 255L, na.rm = TRUE), 1L)
    }
  }
})

test_that("1D threshold legend draws continuous bar, backing bg, dividers, ticks, and non-overlapping labels", {
  v <- testVolumes()
  pdf(NULL); on.exit(dev.off())

  getLegend <- function(ssm, ...) {
    grid::getGrob(grobify(ssm, ...), "legend", grep = TRUE, global = TRUE)
  }
  getTextLabels <- function(leg) {
    trimws(unname(unlist(lapply(leg$children, function(ch) if (inherits(ch, "text")) ch$label))))
  }

  base <- sliceSeries(nrow = 1, ncol = 2, slices = c(10, 12)) %>%
    anatomy(v$anat, 0, 3000)

  # Symmetric 1D legend: 1 raster, default gray50 bg rect, 2 dividers, 5 labels + desc
  ssm1 <- base %>%
    overlay(v$stats, high = 6, symmetric = TRUE, threshold = 3) %>%
    legend("t-stat")
  leg1 <- getLegend(ssm1)
  rasters1 <- Filter(function(ch) inherits(ch, "rastergrob"), leg1$children)
  rects1 <- Filter(function(ch) inherits(ch, "rect"), leg1$children)
  lines1 <- Filter(function(ch) inherits(ch, "lines"), leg1$children)
  expect_length(rasters1, 1L)
  expect_true(any(vapply(rects1, function(r) identical(r$gp$fill, "gray50"), logical(1))))
  expect_length(lines1, 2L)
  expect_equal(getTextLabels(leg1), c("-6", "-3", "0", "3", "6", "t-stat"))

  # bg = NA omits backing fill rect (only border rect with fill = NA remains)
  ssmNoBg <- base %>%
    overlay(v$stats, high = 6, symmetric = TRUE, threshold = 3) %>%
    legend("t-stat", bg = NA)
  rectsNoBg <- Filter(function(ch) inherits(ch, "rect"), getLegend(ssmNoBg)$children)
  expect_true(all(vapply(rectsNoBg, function(r) is.na(r$gp$fill), logical(1))))

  # t_low > 0 adds 2 short ticks (total 4 lines: 2 dividers + 2 ticks) without extra labels
  ssmRange <- base %>%
    overlay(v$stats, high = 6, symmetric = TRUE, threshold = c(1, 3)) %>%
    legend("t-stat")
  legRange <- getLegend(ssmRange)
  expect_length(Filter(function(ch) inherits(ch, "lines"), legRange$children), 4L)
  expect_equal(getTextLabels(legRange), c("-6", "-3", "0", "3", "6", "t-stat"))

  # Null map (high == t_high): interior +-t_high dropped cleanly (no duplicate labels)
  ssmNull <- base %>%
    overlay(v$stats * 0.1, symmetric = TRUE, threshold = 3) %>%
    legend("t")
  expect_equal(getTextLabels(getLegend(ssmNull)), c("-3", "0", "3", "t"))

  # Close threshold (high = 3.1, t_high = 3): interior +-3 dropped so labels never overlap
  ssmClose <- base %>%
    overlay(v$stats, high = 3.1, symmetric = TRUE, threshold = 3) %>%
    legend("t")
  expect_equal(getTextLabels(getLegend(ssmClose)), c("-3.1", "0", "3.1", "t"))

  # One-sided positive & negative legends
  ssmPos <- base %>%
    overlay(v$stats, low = 0, high = 6, symmetric = FALSE, threshold = 3) %>%
    legend("pos")
  expect_equal(getTextLabels(getLegend(ssmPos)), c("0", "3", "6", "pos"))

  ssmNeg <- base %>%
    overlay(v$stats, low = 0, high = -6, symmetric = FALSE, threshold = 3) %>%
    legend("neg")
  expect_equal(getTextLabels(getLegend(ssmNeg)), c("0", "-3", "-6", "neg"))

  # Dark theme: divider lines and border inherit legendPars$col
  legDark <- getLegend(ssm1, bgCol = "black", legendPars = gpar(col = "white"))
  linesDark <- Filter(function(ch) inherits(ch, "lines"), legDark$children)
  expect_true(all(vapply(linesDark, function(l) identical(l$gp$col, "white"), logical(1))))

  # Non-thresholded legend with explicit bg gets backing rect; without explicit bg does not
  ssmStdDef <- base %>% overlay(v$stats, low = 2, high = 5) %>% legend("std")
  expect_length(Filter(function(ch) inherits(ch, "rect"), getLegend(ssmStdDef)$children), 0L)
  ssmStdBg <- base %>% overlay(v$stats, low = 2, high = 5) %>% legend("std", bg = "gray50")
  expect_length(Filter(function(ch) inherits(ch, "rect"), getLegend(ssmStdBg)$children), 1L)
})

test_that("2D dual-coding legend, legend() warnings/validation/repeat, and figureSize() work", {
  v <- testVolumes()
  effect <- v$stats * 0.2
  pdf(NULL); on.exit(dev.off())

  base <- sliceSeries(nrow = 1, ncol = 2, slices = c(10, 12)) %>%
    anatomy(v$anat, 0, 3000)

  # legend() validation for thresholdDescription and bg
  ov <- base %>% overlay(effect, high = 1.2, symmetric = TRUE,
                         threshold = 3, thresholdVolume = v$stats)
  expect_error(ov %>% legend("e", thresholdDescription = c("a", "b")), "one non-NA string")
  expect_error(ov %>% legend("e", thresholdDescription = NA_character_), "one non-NA string")
  expect_error(ov %>% legend("e", thresholdDescription = 1), "one non-NA string")
  expect_error(ov %>% legend("e", bg = c("gray50", "white")), "NULL, NA, or one colour")
  expect_error(ov %>% legend("e", bg = 123), "NULL, NA, or one colour")
  expect_error(ov %>% legend("e", bg = "notacolour"), "valid colour")
  expect_error(ov %>% legend("e", bg = ""), "valid colour")

  # Warning when thresholdDescription is set on non-dual-coded layers
  expect_warning(
    base %>% overlay(v$stats, low = 2, high = 5) %>% legend("t", thresholdDescription = "|t|"),
    "dual-coded"
  )
  expect_warning(
    base %>% overlay(v$stats, high = 6, symmetric = TRUE, threshold = 3) %>%
      legend("t", thresholdDescription = "|t|"),
    "dual-coded"
  )
  expect_warning(
    base %>% contours(v$anat, levels = 1500) %>% legend("c", thresholdDescription = "|t|"),
    "dual-coded"
  )
  # No warning on dual-coded overlay
  expect_no_warning(
    ssm2D <- ov %>% legend("effect", thresholdDescription = "|t|")
  )

  # 2D legend structure
  leg2D <- grid::getGrob(grobify(ssm2D), "legend", grep = TRUE, global = TRUE)
  rasters <- Filter(function(ch) inherits(ch, "rastergrob"), leg2D$children)
  expect_length(rasters, 1L)
  expect_equal(dim(as.matrix(rasters[[1]]$raster)), c(256L, 128L))
  labels2D <- trimws(unname(unlist(lapply(leg2D$children, function(ch) if (inherits(ch, "text")) ch$label))))
  expect_equal(labels2D, c("-1.2", "0", "1.2", "0", "3", "effect", "|t|"))

  # 2D legend width is wider than 1D legend width and figureSize() works in both layouts
  ssm1D <- base %>% overlay(v$stats, high = 6, symmetric = TRUE, threshold = 3) %>%
    legend("effect")
  w1 <- convertWidth(legendWidth(ssm1D$ssl[[1]]), "lines", valueOnly = TRUE)
  w2 <- convertWidth(legendWidth(ssm2D$ssl[[1]]), "lines", valueOnly = TRUE)
  expect_gt(w2, w1)

  szCol <- figureSize(ssm2D, width = 7, layout = "column")
  expect_equal(unname(figureSize(ssm2D, height = szCol[["height"]], layout = "column")["width"]), 7)
  szRow <- figureSize(ssm2D, width = 7, layout = "row")
  expect_equal(unname(figureSize(ssm2D, height = szRow[["height"]], layout = "row")["width"]), 7)
  expect_no_error(draw(ssm2D, layout = "column"))
  expect_no_error(draw(ssm2D, layout = "row"))

  # Repeating legend() on the same layer replaces all fields cleanly
  ssmRep <- ov %>%
    legend("first", digits = 2, thresholdDescription = "a", bg = "white") %>%
    legend("second", digits = 4, thresholdDescription = "b", bg = NA)
  ss <- ssmRep$ssl[[1]]
  expect_length(ss$legendOrder, 1L)
  li <- ss$legendInfo[[ss$legendOrder[[1]]]]
  expect_equal(li$description, "second")
  expect_equal(li$digits, 4)
  expect_equal(li$thresholdDescription, "b")
  expect_true(is.na(li$bg))
  expect_true(li$bgExplicit)
})
