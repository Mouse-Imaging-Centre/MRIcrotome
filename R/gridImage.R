

sliceImage <- function(volume,
                       dimension = 2,
                       slice = NULL,
                       low = min(volume, na.rm = TRUE),
                       high = max(volume, na.rm = TRUE),
                       reverse = FALSE, underTransparent = FALSE,
                       col = gray.colors(255),
                       symmetric=FALSE,
                       rCol = defaultRCol(),
                       alpha=NULL,
                       box=FALSE,
                       interpolate = TRUE,
                       vp=NULL,
                       rotate = 0,
                       flip = "none") {

  s <- getSlice(volume, slice, dimension, rotate, flip)
  if (reverse) {
    m <- -1
  }
  else {
    m <- 1
  }

  imRange <- getRange(volume, low, high)
  s <- scaleSlice(s, imRange[1] * m, imRange[2] *
                          m, underTransparent = underTransparent,
                        reverse = reverse)
  sliceDims <- dim(s)

  if (!is.null(alpha)) {
    if (is.numeric(s)) {
      col <- setAlpha(col, alpha)
      rCol <- setAlpha(rCol, alpha)
    }
    else {
      s[!is.na(s)] <- setAlpha(s[!is.na(s)], alpha)
      dim(s) <- sliceDims
    }
  }

  if (is.numeric(s)) {
    paletteScaledSlice <- scaleSliceToPalette(s, imRange[1],
                                              imRange[2], col)
    colourizedSlice <- col[paletteScaledSlice]
    dim(colourizedSlice) <- sliceDims
  }
  else {
    colourizedSlice <- s
  }
  if (getOption("RMINC_flip_image", TRUE))
    colourizedSlice <- colourizedSlice[, sliceDims[2]:1]
  colourizedSlice <- t(colourizedSlice)
  g <- rasterGrob(colourizedSlice, vp=vp, width = unit(sliceDims[1], "native"),
                  height = unit(sliceDims[2], "native"), interpolate = interpolate)
  if (symmetric) {
    # the negative half, drawn with the reverse colour scale
    return(gList(g, sliceImage(volume, dimension,
                               slice=slice,
                               low = low,
                               high=high,
                               reverse=TRUE,
                               underTransparent=TRUE,
                               col=rCol, vp=vp, interpolate = interpolate,
                               rotate = rotate, flip = flip)))
  }
  gList(g)
}

# Colours with their opacity set to alpha (0 = transparent, 1 = opaque). Takes
# any colour that R knows: names such as "red", "#RRGGBB" and "#RRGGBBAA".
# NA and fully transparent colours stay transparent.
setAlpha <- function(colours, alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha < 0 || alpha > 1)
    stop("'alpha' must be one number between 0 and 1")
  out <- rep(NA_character_, length(colours))
  keep <- !is.na(colours)
  if (!any(keep)) return(out)
  m <- col2rgb(colours[keep], alpha = TRUE)
  a <- ifelse(m[4, ] == 0L, 0L, floor(alpha * 255))
  out[keep] <- rgb(m[1, ], m[2, ], m[3, ], alpha = a, maxColorValue = 255)
  out
}

# Native y position for a y position measured from the first voxel row.
# sliceImage() puts the first row at the bottom when the RMINC_flip_image
# option is TRUE (the default) and at the top when it is FALSE; contours and
# slice indicator lines go through here so that they follow the image.
flipNativeY <- function(y, height) {
  if (getOption("RMINC_flip_image", TRUE)) y else height - y
}

sliceContours <- function(volume,
                          dimension=2,
                          slice=NULL,
                          levels=NULL,
                          vp=NULL,
                          col="white",
                          lty=1,
                          lwd=1,
                          rotate=0,
                          flip="none") {
  if (is.null(levels)) stop("must specify levels")
  s <- getSlice(volume, slice, dimension, rotate, flip)
  d <- dim(s)
  # an empty cell of the grid (no slice) or a flat slice has no contours (R
  # 4.7 warns "all z values are equal" for a flat slice, e.g. one without the
  # label of contours(labels = ))
  if (length(unique(s[is.finite(s)])) < 2) return(gList())

  colVector <- col[floor(seq.int(from=1, to=length(col), length.out = length(levels)))]
  ltyVector <- lty[floor(seq.int(from=1, to=length(lty), length.out = length(levels)))]
  lwdVector <- lwd[floor(seq.int(from=1, to=length(lwd), length.out = length(levels)))]


  # voxel i fills native coordinates i-1 to i, so its centre is at i - 0.5
  lines <- contourLines(seq_len(d[1]) - 0.5, seq_len(d[2]) - 0.5, s, levels=levels) %>%
    map( ~ linesGrob(.$x, flipNativeY(.$y, d[2]), vp=vp, default.units = "native",
                     gp=gpar(col=colVector[match(.$level, levels)],
                             lty=ltyVector[match(.$level, levels)],
                             lwd=lwdVector[match(.$level, levels)])))
  return(do.call(gList, lines))
}



#' Default colour palette for overlays
#'
#' Returns the default colour palette used by \code{\link{overlay}}: a
#' red-to-yellow ramp with 255 colours. Set the \code{MRIcrotomeCol} option
#' to change it, e.g. \code{options(MRIcrotomeCol = heat.colors(255))}.
#'
#' @return A character vector of colours.
#' @export
#' @examples
#' defaultCol()
#' options(MRIcrotomeCol = colorRampPalette(c("white", "red"))(255))
#' defaultCol()[1]
#' options(MRIcrotomeCol = NULL)
defaultCol <- function() {
  getOption("MRIcrotomeCol", colorRampPalette(c("red", "yellow"))(255))
}

#' Default reverse colour palette for overlays
#'
#' Returns the default colour palette used for negative values when
#' \code{symmetric=TRUE} in \code{\link{overlay}}: a blue-to-turquoise ramp
#' with 255 colours. Set the \code{MRIcrotomeRcol} option to change it, e.g.
#' \code{options(MRIcrotomeRcol = cm.colors(255))}.
#'
#' @return A character vector of colours.
#' @export
#' @examples
#' defaultRCol()
defaultRCol <- function() {
  getOption("MRIcrotomeRcol", colorRampPalette(c("blue", "turquoise1"))(255))
}

# Colour range for a volume; whichever of low/high is NULL gets the robust
# 2nd/98th percentile (the same "robust range" FSL uses), so a few extreme
# voxels do not dictate the scale.
getRange <- function (volume, low = NULL, high = NULL) {
  if (is.character(volume)) return(c(NA, NA))
  checkLimit <- function(x, arg) {
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1 || !is.finite(x)))
      stop("'", arg, "' must be one finite number")
  }
  checkLimit(low, "low")
  checkLimit(high, "high")
  if (is.null(low) || is.null(high)) {
    if (all(!is.finite(volume)))
      stop("Cannot choose a colour range: the volume has no finite values. ",
           "Give 'low' and 'high'.")
    q <- quantile(volume, c(0.02, 0.98), na.rm = TRUE, names = FALSE)
    # sparse volumes (e.g. a few labels on a zero background) collapse the
    # robust range to a single value; use the full range instead
    if (q[1] == q[2]) q <- range(volume, na.rm = TRUE)
    if (is.null(low)) low <- q[1]
    if (is.null(high)) high <- q[2]
  }
  checkLimit(low, "low")
  checkLimit(high, "high")
  c(low, high)
}

scaleSlice <- function(slice, low=NULL, high=NULL, underTransparent=TRUE,
                       reverse=FALSE) {
  if (is.character(slice))
    return(slice)

  if (is.null(low)) {
    low <- quantile(slice, 0.5)
  }
  if (is.null(high)) {
    high <- quantile(slice, 0.7)
  }

  # invert if it's a negative scale; the negative half of a symmetric scale
  # (reverse) is negative also when low == high, where high < low is FALSE
  if (high < low || (reverse && high == low)) {
    slice <- slice*-1
    high <- high*-1
    low <- low*-1
  }

  slice[slice >= high] <- high
  slice <- slice - low

  if (underTransparent) {
    under <- NA
  }
  else {
    under <- 0
  }

  slice[slice < 0] <- under
  return(slice)
}

scaleSliceToPalette <- function(slice, low, high, palette){
  if (is.character(slice))
    return(slice)

  dims <- dim(slice)
  # with low == high, scaleSlice() has set every shown value to 0; keep them
  # (they get the first colour) instead of dividing by zero
  width <- abs(high - low)
  if (!is.finite(width) || width == 0) width <- 1
  slice <- #Scale to 0-1
    slice / width

  maxima <- which(slice == 1)
  slice[maxima] <- slice[maxima] - .Machine$double.eps
  slice <- slice * length(palette)
  slice <- floor(slice) + 1
  dim(slice) <- dims

  return(slice)
}

# one slice of a 3D volume (validateVolume() has checked the volume), turned
# as sliceSeries(rotate =, flip =) asks
getSlice <- function(volume, slice, dimension, rotate = 0, flip = "none") {
  s <- switch(as.character(dimension),
              "1" = volume[slice, , ],
              "2" = volume[, slice, ],
              "3" = volume[, , slice],
              stop("dimension must be 1, 2, or 3"))
  orientSlice(s, rotate, flip)
}

# Rotate a slice counterclockwise by `rotate` degrees, then mirror it. Rows of
# the matrix run left to right and columns run up the page (as drawn with the
# default RMINC_flip_image = TRUE).
orientSlice <- function(m, rotate = 0, flip = "none") {
  w <- nrow(m); h <- ncol(m)
  m <- switch(as.character(rotate),
              "0" = m,
              "90" = t(m)[h:1, , drop = FALSE],
              "180" = m[w:1, h:1, drop = FALSE],
              "270" = t(m)[, w:1, drop = FALSE])
  switch(flip,
         none = m,
         horizontal = m[nrow(m):1, , drop = FALSE],
         vertical = m[, ncol(m):1, drop = FALSE])
}

# width and height, in voxels, of the slices of a series as they are drawn
seriesSliceDims <- function(ss, volume) {
  d <- dim(volume)[-ss$dimension]
  if ((ss$rotate %||% 0) %in% c(90, 270)) rev(d) else d
}

# width and height of the slices of a series in physical units: voxels times
# the voxel separations of the two axes that are drawn
seriesCellSize <- function(ss, volume) {
  vs <- (ss$voxelSize %||% c(1, 1, 1))[-ss$dimension]
  if ((ss$rotate %||% 0) %in% c(90, 270)) vs <- rev(vs)
  seriesSliceDims(ss, volume) * vs
}
