# the labels shown next to a colour bar, formatted together so decimals align,
# with at least `digits` significant digits (so an automatic range such as
# -2.0155497 shows as -2.02; whole numbers such as 1400 are never rounded)
legendStrings <- function(low, high, symmetric = FALSE, digits = 3) {
  strings <- if (isTRUE(symmetric)) c(low, high, -low, -high) else c(low, high)
  format(strings, digits = digits, drop0trailing = TRUE)
}

# width needed by the widest legend of a slice series: the sample column, the
# labels, the optional description, and a one-line margin; never below 4 lines
legendWidth <- function(ss, gp = gpar()) {
  w <- unit(4, "lines")
  for (n in ss$legendOrder) {
    li <- ss$legendInfo[[n]]
    if (li$type == "slice" && !is.null(li$threshold) && isTRUE(li$dualCoded)) {
      spec <- thresholdLegend2DSpec(li)
      maxLabel <- max(unit(1, "lines"), grobWidth(textGrob(spec$strings, gp = gp)))
      # 3-line 2D box + 0.25-line gap + labels + optional 1-line description + 0.75-line margins
      wLeg <- maxLabel + unit(4 + !is.null(li$description), "lines")
      # ensure horizontal t_high tick label centered at x = 0.75 of the 3-line box fits
      wLeg <- max(wLeg, unit(2.5, "lines") + 0.5 * grobWidth(textGrob(spec$tHighString, gp = gp)) + unit(0.25, "lines"))
      if (!is.null(li$thresholdDescription)) {
        wLeg <- max(wLeg, grobWidth(textGrob(li$thresholdDescription, gp = gp)) + unit(0.75, "lines"))
      }
      w <- max(w, wLeg)
    } else if (li$type == "slice" && !is.null(li$threshold)) {
      spec <- thresholdLegend1DSpec(li)
      w <- max(w, grobWidth(textGrob(spec$strings, gp = gp)) + unit(2 + !is.null(li$description), "lines"))
    } else {
      strings <- if (li$type == "slice") legendStrings(li$low, li$high, li$symmetric, li$digits %||% 3) else format(contourLegendLevels(li))
      w <- max(w, grobWidth(textGrob(strings, gp = gp)) + unit(2 + !is.null(li$description), "lines"))
    }
  }
  w
}

# what the legend shows for each contour level: the levels, or for a contour
# of labels the label values (its internal level, 0.5, means nothing to a
# reader); a long list of labels is shortened
contourLegendLevels <- function(li) {
  if (is.null(li$labels)) return(li$levels)
  shown <- li$labels[seq_len(min(3, length(li$labels)))]
  paste0(paste(shown, collapse = ", "), if (length(li$labels) > 3) ", ...")
}

contourLegendGrob <- function(levels,
                              col,
                              lty,
                              lwd,
                              description=NULL,
                              colWidth=unit(1, "null"),
                              gp = gpar()
                              ) {

  nrows <- length(levels)

  maxWidth <- grobWidth(textGrob(levels, gp = gp))

  if (is.null(description)) {
    ncols <- 2
    widths <- unit.c(colWidth, maxWidth)
  } else {
    ncols <- 3
    widths <- unit.c(colWidth, maxWidth, unit(1, "lines"))
  }

  vLayout <- viewport(name="layout",
                      layout=grid.layout(nrow = nrows, ncol = ncols,
                                         widths = widths))

  col <- col[floor(seq.int(from=1, to=length(col), length.out = length(levels)))]
  lty <- lty[floor(seq.int(from=1, to=length(lty), length.out = length(levels)))]
  lwd <- lwd[floor(seq.int(from=1, to=length(lwd), length.out = length(levels)))]

  lgrobs <- pmap( list(row=seq_along(levels), col=col, lty=lty, lwd=lwd), function(row,col,lty,lwd)
    linesGrob(x=unit(c(0,1), "native"),
              y=unit(c(0.5,0.5), "native"),
              gp=gpar(col=col, lwd=lwd, lty=lty), vp=viewport(layout.pos.col = 1,layout.pos.row = row)) )
  tgrobs <- map2(levels, seq_along(levels), ~ textGrob(.x, vp=viewport(layout.pos.row = .y,
                                                                      layout.pos.col = 2),
                                                      gp = gp))

  if (!is.null(description)) {
    tgrobs <- c(tgrobs,
                list(textGrob(description, y = unit(0.5, "npc"), rot=90, vp=viewport(layout.pos.row=seq_along(levels),
                                                                                layout.pos.col=3), gp = gp)))
  }

  gTree(name="contourLegend", children=do.call(gList, c(lgrobs, tgrobs)), vp = vLayout)


}

sliceLegendGrob <- function(low, high,
                            col = defaultCol(),
                            rcol = defaultRCol(),
                            symmetric=FALSE,
                            description=NULL,
                            lowText = NULL,
                            highText = NULL,
                            colWidth = unit(1, "null"),
                            gp=gpar(),
                            digits = 3,
                            bg = NULL){

  strings <- legendStrings(low, high, symmetric, digits)
  # widest label, measured at draw time with the legend's own gp so that it is
  # right on any device and font size (measuring here would use whatever device
  # and gpar happen to be current while the pipe is being built)
  maxLength <- max(unit(1, "lines"), grobWidth(textGrob(strings, gp = gp)))

  # construct the viewports; with either have 2 or 3 elements depending on
  # whether there is an outer description
  if (is.null(description)) {
    ncol <- 2
    widths <- unit.c(colWidth, maxLength)
  } else {
    ncol <- 3
    widths <- unit.c(colWidth, maxLength, unit(1, "lines"))
  }
  vLayout <- viewport(name="layout", x=0.55*sum(widths),
                      layout=grid.layout(nrow=3, ncol=ncol,
                                         widths = widths,
                                         heights=unit(c(1,0.5,1), c("null", "lines", "null"))))

  # more viewport creation, with the number of viewports depending on whether the
  # legend is to be symmetric
  if (symmetric == TRUE) {
    vColH <- viewport(layout.pos.row = 1, layout.pos.col = 1, name="colsH")
    vColL <- viewport(layout.pos.row = 3, layout.pos.col = 1, name="colsL")
    vInnerH <- viewport(layout.pos.row = 1, layout.pos.col = 2, name="innerH")
    vInnerL <- viewport(layout.pos.row = 3, layout.pos.col = 2, name="innerL")
    vList <- list(vColH, vColL, vInnerH, vInnerL)
  } else {
    vColH <- viewport(layout.pos.row = 1:3, layout.pos.col = 1, name="colsH")
    vInnerH <- viewport(layout.pos.row = 1:3, layout.pos.col = 2, name="innerH")
    vList <- list(vColH, vInnerH)
  }

  # an extra viewport for the outer description if passed as an arg
  if (!is.null(description)) {
    vOuter <- viewport(layout.pos.row = 1:3, layout.pos.col = 3, name="outer")
    vList[[length(vList)+1]] <- vOuter
  }

  # assemble the list of viewports
  vT <- vpTree(vLayout, do.call(vpList, vList))

  hasBg <- !is.null(bg) && !is.na(bg)

  # onto the list of grobs
  grobList <- list(
    rasterGrob(rev(col), vp=vpPath("layout", "colsH"),
               width = unit(1, "npc"), height=unit(1, "npc")),
    textGrob(strings[1], x=unit(0, "npc"), y = unit(0.0, "npc"),
             gp=gp, vp=vpPath("layout", "innerH"), just=c("left", "bottom")),
    textGrob(strings[2], x=unit(0, "npc"),y = unit(1, "npc"),
             gp=gp, vp=vpPath("layout", "innerH"), just=c("left", "top"))
  )
  if (hasBg) {
    grobList <- c(list(rectGrob(gp = gpar(col = NA, fill = bg),
                                vp = vpPath("layout", "colsH"))),
                  grobList)
  }
  if (symmetric == TRUE) {
    negGrobs <- list(
      rasterGrob(rcol, vp=vpPath("layout", "colsL"),
                 width = unit(1, "npc"), height=unit(1, "npc")),
      textGrob(strings[3], x=unit(0, "npc"),y = unit(1, "npc"),
               gp=gp, vp=vpPath("layout", "innerL"), just=c("left", "top")),
      textGrob(strings[4], x=unit(0, "npc"),y = unit(0.0, "npc"),
               gp=gp, vp=vpPath("layout", "innerL"), just=c("left", "bottom"))
    )
    if (hasBg) {
      negGrobs <- c(list(rectGrob(gp = gpar(col = NA, fill = bg),
                                  vp = vpPath("layout", "colsL"))),
                    negGrobs)
    }
    grobList <- c(grobList, negGrobs)
  }

  if (!is.null(highText)) {
    grobList[[length(grobList)+1]] <-
      textGrob(highText, y = unit(0.5, "npc"), rot=90, gp=gp,
               vp=vpPath("layout", "innerH"))
  }
  if (!is.null(lowText) && isTRUE(symmetric)) {
    grobList[[length(grobList)+1]] <-
      textGrob(lowText, y = unit(0.5, "npc"), rot=90, gp=gp,
               vp=vpPath("layout", "innerL"))
  }
  if (!is.null(description)) {
    grobList[[length(grobList)+1]] <-
      textGrob(description, y = unit(0.5, "npc"), rot=90, gp=gp,
               vp=vpPath("layout", "outer"))
  }
  gl <- do.call(gList, grobList)
  gTree(name="legend", children = gl, childrenvp = vT)
}

# Compute axis endpoints, dividers, t_low ticks, and non-overlapping formatted
# labels for a 1D (single-volume) transparent-threshold colour bar.
thresholdLegend1DSpec <- function(li, minGap = 0.08) {
  low <- li$low
  high <- li$high
  symmetric <- isTRUE(li$symmetric)
  scaleMode <- li$scaleMode %||% (if (symmetric) "symmetric" else "positive")
  t_low <- li$threshold[1]
  t_high <- li$threshold[2]
  digits <- li$digits %||% 3

  if (symmetric) {
    valBottom <- -high
    valTop <- high
  } else {
    valBottom <- low
    valTop <- high
  }

  minV <- min(valBottom, valTop)
  maxV <- max(valBottom, valTop)
  span <- valTop - valBottom

  if (span == 0) {
    vals <- valTop
    ys <- 0.5
    vjusts <- "centre"
    dividers <- numeric(0)
    tLowTicks <- numeric(0)
  } else {
    yPos <- function(v) (v - valBottom) / span
    tol <- 1e-12 * abs(span)
    inRange <- function(v) v >= minV - tol & v <= maxV + tol
    strictInRange <- function(v) v > minV + tol & v < maxV - tol

    candDiv <- switch(scaleMode,
                      symmetric = c(-t_high, t_high),
                      diverging = c(-t_high, t_high),
                      positive = t_high,
                      negative = -t_high,
                      t_high)
    dividers <- yPos(candDiv[inRange(candDiv)])

    tLowTicks <- numeric(0)
    if (t_low > 0 && t_low < t_high) {
      candLow <- switch(scaleMode,
                        symmetric = c(-t_low, t_low),
                        diverging = c(-t_low, t_low),
                        positive = t_low,
                        negative = -t_low,
                        t_low)
      tLowTicks <- yPos(candLow[strictInRange(candLow)])
    }

    keptVals <- c(valBottom, valTop)
    keptYs <- c(0, 1)
    keptVjust <- c("bottom", "top")

    if (symmetric) {
      y0 <- yPos(0)
      if (all(abs(y0 - keptYs) >= minGap)) {
        keptVals <- c(keptVals, 0)
        keptYs <- c(keptYs, y0)
        keptVjust <- c(keptVjust, "centre")
      }
      if (strictInRange(t_high)) {
        yPosT <- yPos(t_high)
        yNegT <- yPos(-t_high)
        if (all(abs(yPosT - keptYs) >= minGap) &&
            all(abs(yNegT - keptYs) >= minGap) &&
            abs(yPosT - yNegT) >= minGap) {
          keptVals <- c(keptVals, -t_high, t_high)
          keptYs <- c(keptYs, yNegT, yPosT)
          keptVjust <- c(keptVjust, "centre", "centre")
        }
      }
    } else {
      candInterior <- switch(scaleMode,
                             diverging = c(0, -t_high, t_high),
                             positive = t_high,
                             negative = -t_high,
                             t_high)
      candInterior <- candInterior[strictInRange(candInterior)]
      for (cv in candInterior) {
        yc <- yPos(cv)
        if (all(abs(yc - keptYs) >= minGap)) {
          keptVals <- c(keptVals, cv)
          keptYs <- c(keptYs, yc)
          keptVjust <- c(keptVjust, "centre")
        }
      }
    }

    ord <- order(keptYs)
    vals <- keptVals[ord]
    ys <- keptYs[ord]
    vjusts <- keptVjust[ord]
  }

  vals[vals == 0] <- 0
  strings <- format(vals, digits = digits, drop0trailing = TRUE)

  list(
    valBottom = valBottom,
    valTop = valTop,
    vals = vals,
    ys = ys,
    vjusts = vjusts,
    strings = strings,
    dividers = dividers,
    tLowTicks = tLowTicks
  )
}

# Build a 1D (single-volume) transparent-threshold legend grob.
sliceThresholdLegend1D <- function(li, colWidth = unit(1, "lines"), gp = gpar()) {
  nRes <- 512L
  spec <- thresholdLegend1DSpec(li)
  scaleMode <- li$scaleMode %||% (if (isTRUE(li$symmetric)) "symmetric" else "positive")
  t_low <- li$threshold[1]
  t_high <- li$threshold[2]
  alphaCeiling <- li$alphaCeiling %||% 1
  bg <- li$bg
  hasBg <- !is.null(bg) && !is.na(bg)
  lineCol <- gp$col %||% "black"

  vals <- seq(spec$valTop, spec$valBottom, length.out = nRes)
  mags <- switch(scaleMode,
                 symmetric = abs(vals),
                 diverging = abs(vals),
                 positive = pmax(vals, 0),
                 negative = pmax(-vals, 0),
                 abs(vals))
  weights <- computeFadeWeights(mags, t_low, t_high, li$fadeFn)
  colours <- mapValuesToColours(vals, li$low, li$high, li$col,
                                rCol = li$rCol, symmetric = li$symmetric)
  rgba <- applyVoxelAlpha(colours, weights, alphaCeiling = alphaCeiling)

  maxLength <- max(unit(1, "lines"), grobWidth(textGrob(spec$strings, gp = gp)))
  hasDesc <- !is.null(li$description)
  if (hasDesc) {
    ncol <- 5L
    widths <- unit.c(colWidth, unit(0.25, "lines"), maxLength,
                     unit(1, "lines"), unit(1, "null"))
  } else {
    ncol <- 4L
    widths <- unit.c(colWidth, unit(0.25, "lines"), maxLength,
                     unit(1, "null"))
  }

  vLayout <- viewport(name = "layout",
                      x = unit(0.25, "lines"),
                      width = unit(1, "npc") - unit(0.25, "lines"),
                      just = "left",
                      layout = grid.layout(nrow = 1L, ncol = ncol, widths = widths))

  vList <- list(
    viewport(layout.pos.row = 1L, layout.pos.col = 1L, name = "bar"),
    viewport(layout.pos.row = 1L, layout.pos.col = 3L, name = "labels")
  )
  if (hasDesc) {
    vList[[length(vList) + 1L]] <- viewport(layout.pos.row = 1L, layout.pos.col = 4L, name = "outer")
  }
  vT <- vpTree(vLayout, do.call(vpList, vList))

  grobList <- list()
  if (hasBg) {
    grobList[[length(grobList) + 1L]] <- rectGrob(gp = gpar(col = NA, fill = bg),
                                                  vp = vpPath("layout", "bar"))
  }
  grobList[[length(grobList) + 1L]] <- rasterGrob(rgba,
                                                  vp = vpPath("layout", "bar"),
                                                  width = unit(1, "npc"),
                                                  height = unit(1, "npc"),
                                                  interpolate = FALSE)
  for (yd in spec$dividers) {
    grobList[[length(grobList) + 1L]] <- linesGrob(x = unit(c(0, 1), "npc"),
                                                   y = unit(c(yd, yd), "npc"),
                                                   gp = gpar(col = lineCol, lwd = 1),
                                                   vp = vpPath("layout", "bar"))
  }
  for (yt in spec$tLowTicks) {
    grobList[[length(grobList) + 1L]] <- linesGrob(
      x = unit.c(unit(1, "npc"), unit(1, "npc") + unit(0.18, "lines")),
      y = unit(c(yt, yt), "npc"),
      gp = gpar(col = lineCol, lwd = 0.75),
      vp = vpPath("layout", "bar")
    )
  }
  grobList[[length(grobList) + 1L]] <- rectGrob(gp = gpar(col = lineCol, fill = NA, lwd = 0.6),
                                                vp = vpPath("layout", "bar"))

  for (k in seq_along(spec$strings)) {
    grobList[[length(grobList) + 1L]] <- textGrob(spec$strings[k],
                                                  x = unit(0, "npc"),
                                                  y = unit(spec$ys[k], "npc"),
                                                  just = c("left", spec$vjusts[k]),
                                                  gp = gp,
                                                  vp = vpPath("layout", "labels"))
  }

  if (hasDesc) {
    grobList[[length(grobList) + 1L]] <- textGrob(li$description,
                                                  y = unit(0.5, "npc"),
                                                  rot = 90,
                                                  gp = gp,
                                                  vp = vpPath("layout", "outer"))
  }

  gTree(name = "legend", children = do.call(gList, grobList), childrenvp = vT)
}

# Compute axis labels for a 2D (dual-coding) transparent-threshold legend.
thresholdLegend2DSpec <- function(li, minGap = 0.08) {
  low <- li$low
  high <- li$high
  symmetric <- isTRUE(li$symmetric)
  t_low <- li$threshold[1]
  t_high <- li$threshold[2]
  digits <- li$digits %||% 3

  if (is.na(low) || is.na(high)) {
    stop("Cannot draw a colour legend for a character colour volume")
  }

  if (symmetric) {
    valBottom <- -high
    valTop <- high
  } else {
    valBottom <- low
    valTop <- high
  }

  span <- valTop - valBottom
  if (span == 0) {
    vals <- valTop
    ys <- 0.5
    vjusts <- "centre"
  } else {
    keptVals <- c(valBottom, valTop)
    keptYs <- c(0, 1)
    keptVjust <- c("bottom", "top")

    minV <- min(valBottom, valTop)
    maxV <- max(valBottom, valTop)
    if (symmetric || (minV < 0 && maxV > 0)) {
      y0 <- (0 - valBottom) / span
      if (all(abs(y0 - keptYs) >= minGap)) {
        keptVals <- c(keptVals, 0)
        keptYs <- c(keptYs, y0)
        keptVjust <- c(keptVjust, "centre")
      }
    }
    ord <- order(keptYs)
    vals <- keptVals[ord]
    ys <- keptYs[ord]
    vjusts <- keptVjust[ord]
  }

  vals[vals == 0] <- 0
  strings <- format(vals, digits = digits, drop0trailing = TRUE)
  tHighString <- trimws(format(t_high, digits = digits, drop0trailing = TRUE))

  list(
    valBottom = valBottom,
    valTop = valTop,
    vals = vals,
    ys = ys,
    vjusts = vjusts,
    strings = strings,
    tLow = t_low,
    tHigh = t_high,
    tHighString = tHighString
  )
}

# Build a 2D (dual-coding) transparent-threshold legend grob:
# vertical axis = primary volume colour; horizontal axis = thresholdVolume opacity.
sliceThresholdLegend2D <- function(li, colWidth = unit(3, "lines"), gp = gpar()) {
  nRow <- 256L
  nCol <- 128L
  spec <- thresholdLegend2DSpec(li)
  t_low <- li$threshold[1]
  t_high <- li$threshold[2]
  alphaCeiling <- li$alphaCeiling %||% 1
  bg <- li$bg
  hasBg <- !is.null(bg) && !is.na(bg)
  lineCol <- gp$col %||% "black"

  yVals <- seq(spec$valTop, spec$valBottom, length.out = nRow)
  rowCols <- mapValuesToColours(yVals, li$low, li$high, li$col,
                                rCol = li$rCol, symmetric = li$symmetric)
  xFrac <- (seq_len(nCol) - 0.5) / nCol
  xMag <- (xFrac / 0.75) * t_high
  colWeights <- computeFadeWeights(xMag, t_low, t_high, li$fadeFn)

  m <- col2rgb(rowCols, alpha = TRUE)
  rIdx <- rep(seq_len(nRow), times = nCol)
  cIdx <- rep(seq_len(nCol), each = nRow)
  a <- as.integer(floor(m[4, rIdx] * colWeights[cIdx] * alphaCeiling))
  a <- pmin(pmax(a, 0L), 255L)
  mat <- matrix(rgb(m[1, rIdx], m[2, rIdx], m[3, rIdx], alpha = a, maxColorValue = 255),
                nrow = nRow, ncol = nCol)

  maxLength <- max(unit(1, "lines"), grobWidth(textGrob(spec$strings, gp = gp)))
  hasDesc <- !is.null(li$description)
  hasTDesc <- !is.null(li$thresholdDescription)
  descW <- if (hasDesc) unit(1, "lines") else unit(0, "lines")
  # adapt box width gracefully in narrow row-layout side panels without clipping
  colW <- min(colWidth,
              max(unit(1.5, "lines"),
                  unit(1, "npc") - unit(0.5, "lines") - maxLength - descW))

  if (hasDesc) {
    ncol <- 5L
    widths <- unit.c(colW, unit(0.25, "lines"), maxLength,
                     unit(1, "lines"), unit(1, "null"))
  } else {
    ncol <- 4L
    widths <- unit.c(colW, unit(0.25, "lines"), maxLength,
                     unit(1, "null"))
  }

  if (hasTDesc) {
    nrow <- 4L
    heights <- unit.c(unit(1, "null"), unit(0.2, "lines"),
                      unit(1, "lines"), unit(1.1, "lines"))
  } else {
    nrow <- 3L
    heights <- unit.c(unit(1, "null"), unit(0.2, "lines"),
                      unit(1, "lines"))
  }

  vLayout <- viewport(name = "layout",
                      x = unit(0.25, "lines"),
                      width = unit(1, "npc") - unit(0.25, "lines"),
                      just = "left",
                      layout = grid.layout(nrow = nrow, ncol = ncol,
                                           widths = widths, heights = heights))

  vList <- list(
    viewport(layout.pos.row = 1L, layout.pos.col = 1L, name = "box"),
    viewport(layout.pos.row = 1L, layout.pos.col = 3L, name = "labels"),
    viewport(layout.pos.row = 3L, layout.pos.col = 1L, name = "xLabels")
  )
  if (hasDesc) {
    vList[[length(vList) + 1L]] <- viewport(layout.pos.row = 1L, layout.pos.col = 4L, name = "outer")
  }
  if (hasTDesc) {
    vList[[length(vList) + 1L]] <- viewport(layout.pos.row = 4L, layout.pos.col = 1L, name = "threshDesc")
  }
  vT <- vpTree(vLayout, do.call(vpList, vList))

  grobList <- list()
  if (hasBg) {
    grobList[[length(grobList) + 1L]] <- rectGrob(gp = gpar(col = NA, fill = bg),
                                                  vp = vpPath("layout", "box"))
  }
  grobList[[length(grobList) + 1L]] <- rasterGrob(mat,
                                                  vp = vpPath("layout", "box"),
                                                  width = unit(1, "npc"),
                                                  height = unit(1, "npc"),
                                                  interpolate = FALSE)
  # vertical threshold divider at x = 0.75 (t_high)
  grobList[[length(grobList) + 1L]] <- linesGrob(x = unit(c(0.75, 0.75), "npc"),
                                                 y = unit(c(0, 1), "npc"),
                                                 gp = gpar(col = lineCol, lwd = 1),
                                                 vp = vpPath("layout", "box"))
  if (t_low > 0 && t_low < t_high) {
    xt <- 0.75 * t_low / t_high
    grobList[[length(grobList) + 1L]] <- linesGrob(
      x = unit(c(xt, xt), "npc"),
      y = unit.c(unit(0, "npc"), unit(0, "npc") - unit(0.15, "lines")),
      gp = gpar(col = lineCol, lwd = 0.75),
      vp = vpPath("layout", "box")
    )
  }
  # subtle box border
  grobList[[length(grobList) + 1L]] <- rectGrob(gp = gpar(col = lineCol, fill = NA, lwd = 0.75),
                                                vp = vpPath("layout", "box"))

  for (k in seq_along(spec$strings)) {
    grobList[[length(grobList) + 1L]] <- textGrob(spec$strings[k],
                                                  x = unit(0, "npc"),
                                                  y = unit(spec$ys[k], "npc"),
                                                  just = c("left", spec$vjusts[k]),
                                                  gp = gp,
                                                  vp = vpPath("layout", "labels"))
  }

  # horizontal opacity-axis labels underneath the 2D box
  grobList[[length(grobList) + 1L]] <- textGrob("0",
                                                x = unit(0, "npc"),
                                                y = unit(1, "npc"),
                                                just = c("left", "top"),
                                                gp = gp,
                                                vp = vpPath("layout", "xLabels"))
  grobList[[length(grobList) + 1L]] <- textGrob(spec$tHighString,
                                                x = unit(0.75, "npc"),
                                                y = unit(1, "npc"),
                                                just = c("centre", "top"),
                                                gp = gp,
                                                vp = vpPath("layout", "xLabels"))

  if (hasDesc) {
    grobList[[length(grobList) + 1L]] <- textGrob(li$description,
                                                  y = unit(0.5, "npc"),
                                                  rot = 90,
                                                  gp = gp,
                                                  vp = vpPath("layout", "outer"))
  }
  if (hasTDesc) {
    tdW <- grobWidth(textGrob(li$thresholdDescription, gp = gp))
    grobList[[length(grobList) + 1L]] <- textGrob(li$thresholdDescription,
                                                  x = max(unit(0.5, "npc"), 0.5 * tdW),
                                                  y = unit(0.5, "npc"),
                                                  just = c("centre", "centre"),
                                                  gp = gp,
                                                  vp = vpPath("layout", "threshDesc"))
  }

  gTree(name = "legend", children = do.call(gList, grobList), childrenvp = vT)
}
