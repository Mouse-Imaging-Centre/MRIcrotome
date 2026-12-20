initMetaSliceSeries <- function() {
  ssm <- new.env(parent = globalenv())
  ssm$seriesCounter=1
  ssm$ssl=list()
  return(ssm)
}

# Every function that takes a volume goes through here, so a file path or a
# volume that was not passed through mincArray() fails with a clear message
# instead of a cryptic grid error.
validateVolume <- function(volume) {
  if (is.character(volume) && length(volume) == 1)
    stop("'volume' must be a 3D array, not a file path. ",
         "Use mincArray(mincGetVolume(\"", volume, "\")) to load it first.")
  if (inherits(volume, "mincSingleDim"))
    stop("'volume' must be a 3D array. Wrap the output of mincGetVolume() in mincArray().")
  if (!is.array(volume) || length(dim(volume)) != 3)
    stop("'volume' must be a 3D array. Got an object of class ",
         paste(class(volume), collapse = "/"), " with ", length(dim(volume)), " dimensions.")
  invisible(volume)
}


#' Initialize a slice series
#'
#' Starts a new slices series, sets dimensions, slices to use, and rows and
#' columns.
#'
#' @param ssm Provided as part of an ongoing pipe, not usually specified by user
#' @param slices A vector of integers representing which slices to use. Can be
#'   NULL, in which case nrow and ncol together with begin and end are used.
#'   If you give \code{slices} and only one of \code{nrow} or \code{ncol},
#'   the other is calculated from the number of slices. If you give neither,
#'   the slices go in one row (or in the rows of the previous series).
#' @param nrow Rows in the slice series. If NULL and \code{slices} is given,
#'   calculated from the number of slices (or 1 if \code{ncol} is also NULL).
#'   Otherwise set to 1 if NULL and \code{ncol} is specified.
#' @param ncol Columns in the slice series. If NULL and \code{slices} is given,
#'   calculated from the number of slices. Otherwise set to 1 if NULL and
#'   \code{nrow} is specified.
#' @param dimension Dimension as integer (1, 2, or 3) for slice series.
#' @param begin First slice. Can be NULL if slices explicitly specified.
#' @param end Last slice. Can be NULL if slices explicitly specified. A
#'   negative value counts back from the last slice of the volume, as in
#'   RMINC's \code{mincPlotSliceSeries()}: the last slice is
#'   \code{dim(volume)[dimension] + end}, so \code{begin = 11, end = -10}
#'   leaves out 10 slices at each side. A negative \code{end} carries over to
#'   later series as a negative value, so each series gets the same margin,
#'   also along a dimension with another number of slices. As with positive
#'   values, a \code{begin} after the end gives the slices in the opposite
#'   order (RMINC stops instead).
#' @param rotate Rotate each slice counterclockwise by 0 (the default), 90,
#'   180 or 270 degrees. For 90 and 270 the slices change from wide to tall,
#'   and the layout of the series follows. With
#'   \code{options(RMINC_flip_image = FALSE)} the image is drawn upside down,
#'   so the same value turns it clockwise.
#' @param flip Mirror each slice after the rotation: \code{"none"} (the
#'   default), \code{"horizontal"} (left and right change places) or
#'   \code{"vertical"} (top and bottom change places).
#'
#'   Like the other arguments, \code{rotate} and \code{flip} carry over to
#'   later series in the pipe unless you give them again. They apply to each
#'   layer of the series (anatomy, overlays and contours), so the layers stay
#'   aligned. Slice indicators are not turned: they show a view along another
#'   dimension.
#' @param voxelSize The voxel separations along the three array dimensions,
#'   for example \code{c(0.1, 0.1, 0.5)}. With the default (NULL, which means
#'   \code{c(1, 1, 1)}) each voxel is drawn as a square. Give the separations
#'   of a volume whose voxels are not cubes, so that its slices and slice
#'   indicators are drawn with their real proportions. Only the ratios
#'   matter, so any unit works. Like the other arguments, it carries over to
#'   later series. For a MINC file read with RMINC, the separations in array
#'   order are \code{rev(abs(RMINC::minc.separation.sizes(file)))}, because
#'   \code{mincArray()} reverses the file's dimension order.
#'
#' @return Returns the slices series info for passing along the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   draw()
#'
#' # explicit slices; ncol is calculated from their number
#' sliceSeries(nrow = 1, slices = c(40, 60, 80)) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   draw()
#'
#' # the same slices turned a quarter turn, then mirrored
#' sliceSeries(nrow = 1, slices = c(40, 60, 80), rotate = 90) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   sliceSeries(flip = "horizontal") %>%
#'   anatomy() %>%
#'   draw()
sliceSeries <- function(ssm=NULL,
                        slices=NULL,
                        nrow=NULL,
                        ncol=NULL,
                        dimension=NULL,
                        begin=NULL,
                        end=NULL,
                        rotate=NULL,
                        flip=NULL,
                        voxelSize=NULL) {

  checkCount <- function(x, arg) {
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 1 || x != round(x)))
      stop("'", arg, "' must be one whole number of 1 or more")
  }
  checkCount(nrow, "nrow")
  checkCount(ncol, "ncol")
  if (!is.null(dimension) && (!is.numeric(dimension) || length(dimension) != 1 ||
                              is.na(dimension) || !(dimension %in% 1:3)))
    stop("'dimension' must be 1, 2, or 3")
  if (!is.null(rotate) && (!is.numeric(rotate) || length(rotate) != 1 ||
                           !(rotate %in% c(0, 90, 180, 270))))
    stop("'rotate' must be 0, 90, 180 or 270")
  if (!is.null(flip)) flip <- match.arg(flip, c("none", "horizontal", "vertical"))
  if (!is.null(voxelSize) && (!is.numeric(voxelSize) || length(voxelSize) != 3 ||
                              any(!is.finite(voxelSize)) || any(voxelSize <= 0)))
    stop("'voxelSize' must be three positive numbers, one for each array dimension")

  # with explicit slices, calculate the missing nrow or ncol from their number
  if (!is.null(slices)) {
    n <- length(slices)
    if (n == 0) stop("'slices' must contain at least one slice number")
    if (is.null(nrow) && is.null(ncol))
      nrow <- if (is.null(ssm)) 1 else ssm$ssl[[ssm$seriesCounter]]$nrow
    if (is.null(ncol)) ncol <- ceiling(n / nrow)
    if (is.null(nrow)) nrow <- ceiling(n / ncol)
  }

  # ssm (the first arg) is provided if this is part of an ongoing pipe, but should be
  # null if this is the first initialization
  if (is.null(ssm)) {
    ssm <- initMetaSliceSeries()
    # it is the first time sliceSeries was called in a pipe,
    # so check that necessary args are present
    if (is.null(nrow) && is.null(ncol)) stop("Must specify either nrow or ncol or both")

    # if only one of nrow or ncol is specified, set the other to 1
    if (is.null(nrow)) nrow <- 1
    if (is.null(ncol)) ncol <- 1

    # use a default dimension of 2
    if (is.null(dimension)) dimension <- 2

  }
  else {
    ssm <- cloneSSM(ssm)
    ssm$seriesCounter = ssm$seriesCounter+1
  }

  if (is.null(nrow)) nrow <- ssm$ssl[[ssm$seriesCounter-1]]$nrow
  if (is.null(ncol)) ncol <- ssm$ssl[[ssm$seriesCounter-1]]$ncol

  # initialize sliceSeries list; in all cases use the previous sliceSeries' values
  # if they were not specified here
  prev <- if (ssm$seriesCounter > 1) ssm$ssl[[ssm$seriesCounter-1]] else list()
  l <- list(nrow=nrow,
            ncol=ncol,
            dimension=if (is.null(dimension)) ssm$ssl[[ssm$seriesCounter-1]]$dimension else dimension,
            slices=slices,
            begin=if (is.null(begin) && ssm$seriesCounter>1) ssm$ssl[[ssm$seriesCounter-1]]$begin else begin,
            end=if (is.null(end) && ssm$seriesCounter>1) ssm$ssl[[ssm$seriesCounter-1]]$end else end,
            rotate=if (is.null(rotate)) prev$rotate %||% 0 else rotate,
            flip=if (is.null(flip)) prev$flip %||% "none" else flip,
            voxelSize=if (is.null(voxelSize)) prev$voxelSize %||% c(1, 1, 1) else voxelSize,
            seriesVP=NULL,
            order=list(),
            legendInfo=list(),
            legendOrder=list(),
            sliceIndicator=NULL,
            title=list())
  class(l) <- c("sliceSeries", "list")
  ssm$ssl[[ssm$seriesCounter]] <- l

  return(ssm)
}

#' Compute bounding box of a mask volume
#'
#' Given a binary mask, returns the begin and end slices along the
#' specified dimension, with optional padding. Useful for setting the
#' \code{begin} and \code{end} arguments of \code{\link{sliceSeries}}.
#'
#' @param mask A 3D array where non-zero values indicate the region of interest.
#' @param dimension The dimension (1, 2, or 3) along which to compute bounds.
#' @param padding Number of voxels to add as padding on each side. Defaults to 10.
#'
#' @return A named numeric vector with elements \code{begin} and \code{end}.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' whiteMatter <- v$labels == 2
#' bounds <- maskBounds(whiteMatter, dimension = 2, padding = 2)
#' bounds
#' sliceSeries(nrow = 1, ncol = 4, begin = bounds["begin"], end = bounds["end"]) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   draw()
maskBounds <- function(mask, dimension, padding = 10) {
  if (!is.array(mask) || length(dim(mask)) != 3)
    stop("'mask' must be a 3D array")
  if (!is.numeric(dimension) || length(dimension) != 1 || !(dimension %in% 1:3))
    stop("'dimension' must be 1, 2, or 3")
  inMask <- apply(mask != 0, dimension, any, na.rm = TRUE)
  if (!any(inMask))
    stop("mask contains no non-zero values")
  r <- range(which(inMask))
  c(begin = max(1, r[1] - padding), end = min(dim(mask)[dimension], r[2] + padding))
}

# fields of a slice series; a layer is stored next to them, so it cannot
# use one of these names
reservedLayerNames <- c("nrow", "ncol", "dimension", "slices", "begin", "end",
                        "seriesVP", "order", "legendInfo", "legendOrder",
                        "sliceIndicator", "title", "titleSide", "legendGlobal",
                        "anatomySpec", "rotate", "flip", "voxelSize")

# The name under which a new layer is stored. A name that the user gives must
# be new in the series; with no name, use the default if it is free, otherwise
# make a unique one, so that a second layer never replaces the first.
layerName <- function(ssm, name, default) {
  ss <- getSS(ssm)
  used <- unlist(ss$order)
  if (is.null(name)) {
    if (!(default %in% used)) return(default)
    i <- length(ss$order) + 1
    candidate <- paste0(default, "#", ssm$seriesCounter, "_", i)
    while (candidate %in% used) {
      i <- i + 1
      candidate <- paste0(default, "#", ssm$seriesCounter, "_", i)
    }
    return(candidate)
  }
  if (!is.character(name) || length(name) != 1 || is.na(name) || name == "")
    stop("'name' must be one non-empty string")
  if (name %in% reservedLayerNames)
    stop("'", name, "' cannot be used as a layer name. Do not use these names: ",
         paste(reservedLayerNames, collapse = ", "))
  if (name %in% used)
    stop("A layer named '", name, "' is already in this slice series. ",
         "Give each layer a different name.")
  name
}

getSS <- function(ssm) {
  return(ssm$ssl[[ssm$seriesCounter]])
}
# Each pipe step returns a changed copy and leaves its input as it was, so a
# partial pipe can be stored and extended in more than one way. The slice
# series list is copied with the environment (R copies lists on change).
cloneSSM <- function(ssm) {
  list2env(as.list(ssm, all.names = TRUE), parent = globalenv())
}
putSS <- function(ssm, ss) {
  ssm <- cloneSSM(ssm)
  ssm$ssl[[ssm$seriesCounter]] <- ss
  ssm
}

makeSlices <- function(ss, volume) {
  validateVolume(volume)
  if (is.null(ss$seriesVP)) {
    # the cells have the physical size of a slice, so voxels that are not
    # square keep their proportions; inside a cell, grobs use voxel units
    cell <- seriesCellSize(ss, volume)
    gl <- grid.layout(nrow=ss$nrow, ncol=ss$ncol,
                      widths=rep(cell[1], ss$ncol),
                      heights=rep(cell[2], ss$nrow), respect = TRUE)
    ss$seriesVP <- viewport(layout = gl)
  }
  n <- dim(volume)[ss$dimension]
  fromRange <- is.null(ss$slices)
  if (fromRange) {
    # the defaults are not stored in ss$begin/ss$end, so that a later series
    # inherits only what the user gave (a later series can have another
    # dimension, with another number of slices)
    d <- dim(volume)
    begin <- if (is.null(ss$begin)) 1 else ss$begin
    end <- if (is.null(ss$end)) d[ss$dimension] else ss$end
    checkBound <- function(x, arg) {
      if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x != round(x))
        stop("'", arg, "' must be one whole number")
    }
    checkBound(begin, "begin")
    checkBound(end, "end")
    # a negative end counts back from the last slice, as in RMINC's
    # mincPlotSliceSeries(): end = -25 stops 25 slices before the end
    if (end < 0) end <- d[ss$dimension] + end
    bounds <- c(begin, end)
    badBounds <- bounds < 1 | bounds > n
    if (any(badBounds))
      stop("Slices must be whole numbers from 1 to ", n, " (dimension ", ss$dimension,
           " of the volume has ", n, " slices). Not valid: ",
           paste(unique(bounds[badBounds]), collapse = ", "),
           ". Check 'begin' and 'end'.")
    nslices <- ss$nrow*ss$ncol
    ss$slices <- ceiling(seq(begin, end, length=nslices))
  }

  s <- ss$slices
  if (!is.numeric(s) || length(s) == 0)
    stop("'slices' must be a non-empty vector of whole numbers")
  bad <- !is.finite(s) | s < 1 | s > n | s != round(s)
  if (any(bad))
    stop("Slices must be whole numbers from 1 to ", n, " (dimension ", ss$dimension,
         " of the volume has ", n, " slices). Not valid: ",
         paste(unique(s[bad]), collapse = ", "),
         if (fromRange) ". Check 'begin' and 'end'." else ".")

  # fewer slices than cells leaves the last cells empty (e.g. 5 slices in a
  # 2 x 3 grid); more slices than cells drops the extra ones
  if (length(ss$slices) > ss$ncol*ss$nrow)
    warning("Only the first ", ss$ncol*ss$nrow, " of the ", length(ss$slices),
            " slices are drawn, because nrow * ncol is ", ss$ncol*ss$nrow, ".",
            call. = FALSE)

  return(ss)
}


#' Add anatomy slices
#'
#' Adds the anatomy slices, or anything that can serve as an underlay.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param volume 3D matrix representing the volume from which to obtain slices.
#'   Can be either numbers or hexadecimal colours
#' @param low Inclusive lower end of colour scale. If NULL, the 2nd percentile
#'   of the volume is used. Ignored if volume is a matrix of hexadecimals.
#' @param high Inclusive upper end of colour scale. If NULL, the 98th percentile
#'   of the volume is used. Ignored if volume is a matrix of hexadecimals.
#' @param col The colour scale. Defaults to gray.
#' @param alpha Value between 0 and 1, 0 being full transparent and 1 fully opaque.
#' @param name An optional name. It must be different from the names of the
#'   other layers and reserved fields of the slice series. With no name, the
#'   first anatomy layer of a series is named \code{"anatomy"} and each later
#'   one gets a unique name.
#'
#' @details If \code{volume} is NULL, the most recent earlier \code{anatomy()}
#'   call with a volume is repeated for the current slice series, with that
#'   call's volume, \code{low}, \code{high}, \code{col} and \code{alpha}. The
#'   slices, rows, columns and dimension come from the current series. Give
#'   \code{low}, \code{high}, \code{col} or \code{alpha} to change only that
#'   value.
#'
#' @return The slices series for continuation down the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   draw()
#'
#' # reuse the anatomy in a second series along another dimension
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   sliceSeries(dimension = 1, begin = 26, end = 72) %>%
#'   anatomy() %>%
#'   draw()
anatomy <- function(ssm, volume=NULL, low=NULL, high=NULL,
                    col=gray.colors(255, start=0), alpha=NULL, name="anatomy") {
  # with no volume, repeat the most recent earlier anatomy call, but slice it
  # for the current series (its slices, rows, columns and dimension)
  if (is.null(volume)) {
    spec <- NULL
    for (i in rev(seq_len(ssm$seriesCounter - 1))) {
      spec <- ssm$ssl[[i]]$anatomySpec
      if (!is.null(spec)) break
    }
    if (is.null(spec)) stop("A volume must be specified the first time anatomy is used")
    volume <- spec$volume
    if (missing(low)) low <- spec$low
    if (missing(high)) high <- spec$high
    if (missing(col)) col <- spec$col
    if (missing(alpha)) alpha <- spec$alpha
  }
  name <- layerName(ssm, if (missing(name)) NULL else name, "anatomy")
  ssm <- slice(ssm, volume, low, high, col=col, alpha=alpha, name=name)
  ss <- getSS(ssm)
  ss$anatomySpec <- list(volume=volume, low=low, high=high, col=col, alpha=alpha)
  putSS(ssm, ss)
}


#' Add overlay slices
#'
#' Adds overlay slices; usually used for statistics, but can be anything.
#' Differs from anatomy in that the background is transparent. Supports
#' transparent thresholding (also known as highlighting) so subthreshold
#' voxels fade smoothly instead of disappearing abruptly.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param volume 3D matrix representing the volume from which to obtain slices.
#'   Can be either numbers or hexadecimal colours. When \code{threshold} is set,
#'   a colour volume requires a numeric \code{thresholdVolume}.
#' @param low Inclusive lower end of colour scale. If symmetric=TRUE, then treat
#'   this as an absolute value (i.e. 2 would be >2 and < -2). If NULL, the 2nd
#'   percentile of the volume (of its absolute values if symmetric=TRUE) is
#'   used, except when \code{threshold} is set in single-volume mode (or with
#'   \code{symmetric = TRUE} in dual-coding mode), where it defaults to 0.
#'   Ignored if volume is a matrix of hexadecimals.
#' @param high Inclusive upper end of colour scale. If NULL, the 98th percentile
#'   of the volume (of its absolute values if symmetric=TRUE) is used. When
#'   \code{threshold} is set in single-volume mode, \code{high} is at least the
#'   upper threshold.
#' @param col The colour scale. Defaults to \code{\link{defaultCol}()}, a
#'   red-yellow ramp that can be changed with \code{options(MRIcrotomeCol = ...)}.
#' @param symmetric Whether the colour scale is symmetric.
#' @param rCol The reverse colour scale. Used if symmetric=TRUE. Defaults to
#'   \code{\link{defaultRCol}()}, a blue-turquoise ramp that can be changed
#'   with \code{options(MRIcrotomeRcol = ...)}.
#' @param alpha Value between 0 and 1, 0 being full transparent and 1 fully opaque.
#'   When \code{threshold} is set, \code{alpha} sets the maximum opacity of
#'   suprathreshold voxels (default 1 when NULL).
#' @param underTransparent Whether to make the under colour transparent. Defaults to TRUE.
#'   When \code{threshold} is set, values below \code{low} clamp to the bottom
#'   colour of the scale and opacity fades them smoothly to transparent instead.
#' @param name An optional name. It must be different from the names of the
#'   other layers and reserved fields of the slice series. With no name, the
#'   first overlay layer of a series is named \code{"overlay"} and each later
#'   one gets a unique name.
#' @param box Whether to draw a box around the overlay. Defaults to FALSE.
#' @param interpolate Logical; whether to apply linear interpolation to the
#'   overlay image when drawing. Set to \code{FALSE} for sharp boundaries
#'   (e.g., label overlays with discrete colours). Defaults to TRUE.
#' @param threshold Optional transparent threshold (Taylor et al., 2025). If
#'   NULL (the default), standard hard thresholding via \code{low} is used. Give
#'   one positive finite number \code{t} to draw voxels with magnitude
#'   \code{>= t} at full opacity and fade voxels in \code{(0, t)} down to
#'   transparent at 0. Give a length-2 vector \code{c(t_low, t_high)} with
#'   \code{0 <= t_low <= t_high} and \code{t_high > 0} to keep magnitudes
#'   \code{<= t_low} fully transparent, fade across \code{(t_low, t_high)}, and
#'   draw magnitudes \code{>= t_high} opaque. Setting \code{t_low == t_high}
#'   gives a hard opacity cutoff at \code{t_high}.
#' @param thresholdVolume Optional numeric 3D array with the same dimensions as
#'   \code{volume} for dual-coding overlays: \code{volume} sets the colour (for
#'   example, effect size) and \code{abs(thresholdVolume)} sets the opacity (for
#'   example, a t-statistic). Requires \code{threshold}.
#' @param fade Controls how opacity falls between \code{t_low} and
#'   \code{t_high} when \code{threshold} is set: \code{"quadratic"} (default,
#'   \code{u^2}), \code{"linear"} (\code{u}), a single positive finite numeric
#'   exponent \code{p} (\code{u^p}), or a function mapping \code{u} in
#'   \code{[0, 1]} to numeric weights in \code{[0, 1]}. Ignored with a warning
#'   if changed from the default when \code{threshold} is NULL.
#'
#' @details Transparent thresholding (Taylor et al., 2025,
#'   \url{https://pmc.ncbi.nlm.nih.gov/articles/PMC12036441/}) shows
#'   suprathreshold voxels at full opacity (or \code{alpha}) while smoothly
#'   fading subthreshold voxels toward transparent. This preserves spatial
#'   context, reduces threshold sensitivity, and helps reveal artefacts outside
#'   the main clusters. Combine \code{overlay(..., threshold = ...)} with
#'   \code{\link{contours}} to outline suprathreshold regions.
#'
#'   In single-volume mode (\code{thresholdVolume = NULL}), opacity uses
#'   \code{abs(volume)} when \code{symmetric = TRUE} or when the scale crosses
#'   zero, \code{pmax(volume, 0)} for positive one-sided scales, and
#'   \code{pmax(-volume, 0)} for negative one-sided scales. In dual-coding mode
#'   (\code{thresholdVolume} supplied), opacity always uses
#'   \code{abs(thresholdVolume)}, and \code{\link{legend}} draws a 2D legend
#'   showing colour along the vertical axis and opacity along the horizontal
#'   axis.
#'
#' @references Taylor, P. A., Reynolds, R. C., Calhoun, V., Gonzalez-Castillo,
#'   J., Handwerker, D. A., Bandettini, P. A., Mejia, A. F., & Chen, G. (2025).
#'   Highlight results, don't hide them: Enhance interpretation, reduce biases
#'   and improve reproducibility. \emph{NeuroImage}, 312, 121210.
#'   \url{https://pmc.ncbi.nlm.nih.gov/articles/PMC12036441/}
#'   (arXiv:2504.07824).
#'
#' @return The slices series for continuation down the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   draw()
#'
#' # labels as an overlay, with sharp edges
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$labels, low = 1, high = 2, col = c("steelblue", "orange"),
#'           alpha = 0.4, interpolate = FALSE) %>%
#'   draw()
#'
#' # transparent thresholding with a suprathreshold contour outline
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, high = 8, symmetric = TRUE, threshold = 3.5) %>%
#'   legend("t-statistics") %>%
#'   contours(abs(v$stats), levels = 3.5, col = "black", lwd = 1) %>%
#'   draw()
#'
#' # dual-coding: one volume sets colour and another sets opacity
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$effect, high = 1, symmetric = TRUE,
#'           threshold = 3.5, thresholdVolume = v$stats) %>%
#'   legend("T2w slope (/mo)", thresholdDescription = "|t|") %>%
#'   draw()
overlay <- function(ssm, volume, low=NULL, high=NULL, col=defaultCol(),
                    symmetric=FALSE, rCol=defaultRCol(), alpha=NULL,
                    underTransparent = TRUE, name=NULL, box=FALSE,
                    interpolate = TRUE,
                    threshold = NULL, thresholdVolume = NULL,
                    fade = "quadratic") {
  if (is.null(threshold) && is.null(thresholdVolume) &&
      !missing(fade) && !identical(fade, "quadratic")) {
    warning("'fade' is ignored when 'threshold' is NULL", call. = FALSE)
  }
  name <- layerName(ssm, name, "overlay")
  slice(ssm, volume, low, high, col=col, name=name, underTransparent = underTransparent, symmetric = symmetric,
        rCol=rCol, alpha=alpha, box=box, interpolate = interpolate,
        threshold = threshold, thresholdVolume = thresholdVolume, fade = fade)
}


#' Add a title to a slice series
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param title The text that will be used for the title.
#' @param side Which side of the slices to put the title on in row layout
#'   (\code{draw(layout = "row")}): \code{"right"} (default) or \code{"left"}.
#'   Ignored in column layout, where titles go above the slices.
#'
#' @return The slices series for continuation down the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   addtitle("Anatomy") %>%
#'   sliceSeries() %>%
#'   anatomy() %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   addtitle("Stats") %>%
#'   legend("t-statistics") %>%
#'   draw()
addtitle <- function(ssm, title, side = "right") {
  side <- match.arg(side, c("left", "right"))
  ss <- getSS(ssm)
  ss$title <- title
  ss$titleSide <- side
  ssm <- putSS(ssm, ss)
  return(ssm)
}

#' Add a legend
#'
#' Adds a legend based on the current slice series. Colour bars, contours, etc.,
#' are taken from the immediately preceding element. A second \code{legend()}
#' call for the same element replaces its settings (\code{description},
#' \code{digits}, \code{thresholdDescription}, and \code{bg}); it does not add
#' a second legend.
#'
#' @section Name clash with the graphics package:
#' When MRIcrotome is attached (\code{library(MRIcrotome)}), this
#' \code{legend()} masks \code{\link[graphics]{legend}}, which adds a
#' legend to a base graphics plot. R says so when the package is attached.
#' To use the base graphics function in the same session, call it as
#' \code{graphics::legend()}. Code that does not attach MRIcrotome can call
#' this one as \code{MRIcrotome::legend()}.
#'
#' @section Transparent thresholding legends:
#' When the preceding layer is an \code{\link{overlay}} with \code{threshold}
#' set, \code{legend()} draws a threshold-aware legend over the backing colour
#' \code{bg} (so the fading opacity is visible):
#' \itemize{
#'   \item In single-volume mode, a continuous 1D bar shows the fade and marks
#'     the threshold with horizontal divider lines.
#'   \item In dual-coding mode (\code{thresholdVolume} set), a 2D legend shows
#'     the primary volume colour along the vertical axis and the
#'     \code{thresholdVolume} opacity along the horizontal axis, with a
#'     vertical divider line at the upper threshold.
#' }
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param description The text that will be used to describe the legend. Can be
#'   NULL, in which case the colour bar is shown without a description.
#' @param global If TRUE, and the figure is drawn with \code{layout = "row"},
#'   the legend spans all rows as one shared legend for the whole figure
#'   instead of sitting beside its own slice series. In column layout a legend
#'   already spans the full height, so this has no effect there. All legends
#'   of a slice series share one side panel, so if any \code{legend()} call of
#'   the series has \code{global = TRUE}, the whole panel is global.
#' @param digits The smallest number of significant digits in the numbers of a
#'   colour bar, from 1 to 22. Defaults to 3. The numbers are formatted
#'   together with \code{format()}, so the whole-number part of a number
#'   such as 1400 is kept; but when the numbers differ very much in size (for
#'   example 0.0012 and 1234), R can use scientific notation.
#' @param thresholdDescription Optional label shown beneath the horizontal
#'   opacity axis of a 2D dual-coding legend (when the preceding
#'   \code{\link{overlay}} uses \code{thresholdVolume}). Must be NULL or one
#'   non-NA string. Emits a warning if set on a layer that is not dual-coded.
#' @param bg Backing fill colour drawn behind a transparent-threshold legend
#'   (or behind a standard colour bar when \code{bg} is given explicitly).
#'   Defaults to \code{"gray50"}. Set to \code{NA} or \code{NULL} to omit the
#'   backing fill.
#'
#' @return The slices series for continuation down the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   addtitle("Anatomy") %>%
#'   sliceSeries() %>%
#'   anatomy() %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   addtitle("Stats") %>%
#'   legend("t-statistics") %>%
#'   draw()
#'
#' # one colour bar for three views drawn as rows
#' sliceSeries(nrow = 1, ncol = 5, begin = 34, end = 88, dimension = 2) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   sliceSeries(dimension = 1, begin = 26, end = 72) %>%
#'   anatomy() %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   sliceSeries(dimension = 3, begin = 20, end = 58) %>%
#'   anatomy() %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics", global = TRUE) %>%
#'   draw(layout = "row")
#'
#' # 2D legend for a dual-coded transparent-threshold overlay
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$effect, high = 1, symmetric = TRUE,
#'           threshold = 3.5, thresholdVolume = v$stats) %>%
#'   legend("T2w slope (/mo)", thresholdDescription = "|t|", bg = "gray40") %>%
#'   draw()
legend <- function(ssm, description=NULL, global=FALSE, digits=3,
                   thresholdDescription=NULL, bg="gray50") {
  if (!is.numeric(digits) || length(digits) != 1 || is.na(digits) ||
      digits != round(digits) || digits < 1 || digits > 22)
    stop("'digits' must be one whole number from 1 to 22")
  if (!is.null(thresholdDescription) &&
      (!is.character(thresholdDescription) || length(thresholdDescription) != 1 ||
       is.na(thresholdDescription)))
    stop("'thresholdDescription' must be NULL or one non-NA string")
  if (!is.null(bg)) {
    if (length(bg) != 1 || (!is.na(bg) && !is.character(bg)))
      stop("'bg' must be NULL, NA, or one colour string")
    if (is.character(bg) && !is.na(bg)) {
      tryCatch(col2rgb(bg), error = function(e)
        stop("'bg' must be NULL, NA, or a valid colour string: ", conditionMessage(e),
             call. = FALSE))
    }
  }
  ss <- getSS(ssm)
  if (length(ss$order) == 0)
    stop("legend() must come after a layer (anatomy(), overlay() or contours()) ",
         "in the same slice series")
  last <- ss$order[[length(ss$order)]]
  li <- ss[["legendInfo"]][[last]]
  if (!is.null(thresholdDescription) &&
      (!identical(li$type, "slice") || !isTRUE(li$dualCoded))) {
    warning("'thresholdDescription' is only used for dual-coded overlays (with 'thresholdVolume')",
            call. = FALSE)
  }
  # a second legend() on the same layer changes that legend, not adds one
  if (!(last %in% unlist(ss$legendOrder))) ss$legendOrder <- c(ss$legendOrder, last)
  ss[["legendInfo"]][[last]]$description = description
  ss[["legendInfo"]][[last]]$digits = digits
  ss[["legendInfo"]][[last]]$thresholdDescription = thresholdDescription
  ss[["legendInfo"]][[last]]$bg = bg
  ss[["legendInfo"]][[last]]$bgExplicit = !missing(bg)
  # the side panel of a series is either global or not; once one of its
  # legends asks for global, it stays global
  ss$legendGlobal <- isTRUE(ss$legendGlobal) || isTRUE(global)
  ssm <- putSS(ssm, ss)
  return(ssm)
}

slice <- function(ssm, volume, low, high, col, underTransparent = FALSE, symmetric=FALSE,
                  rCol=defaultRCol(), alpha=NULL, name=NULL, box=FALSE, interpolate = TRUE,
                  threshold = NULL, thresholdVolume = NULL, fade = "quadratic") {
  ss <- getSS(ssm)
  ss <- makeSlices(ss, volume)

  if (is.null(threshold) && is.null(thresholdVolume)) {
    # Standard non-thresholded path (unchanged for backward compatibility)
    if (!is.character(volume)) {
      r <- getRange(if (symmetric) abs(volume) else volume, low, high)
      low <- r[1]; high <- r[2]
      if (isTRUE(low == high))
        warning("low and high are both ", low, ", so the colour scale has only one ",
                "value: voxels at or above it get the first colour of the scale.",
                call. = FALSE)
    }
    sliceList <- list()
    counter <- 1
    sliceDims <- seriesSliceDims(ss, volume)
    for (i in 1:ss$nrow) {
      for (j in 1:ss$ncol) {
        sliceList[[counter]] <- sliceImage(volume, ss$dimension, low, high, col=col,
                                           slice=ss$slices[counter],
                                           rotate = ss$rotate %||% 0,
                                           flip = ss$flip %||% "none",
                                           underTransparent = underTransparent,
                                           symmetric = symmetric,
                                           rCol = rCol, alpha=alpha, box=box,
                                           interpolate = interpolate,
                                           vp=viewport(layout.pos.row = i,
                                                       layout.pos.col = j,
                                                       xscale=c(0, sliceDims[1]),
                                                       yscale=c(0, sliceDims[2])))
        counter <- counter+1
      }
    }
    ss[[name]] <- sliceList
    ss[["legendInfo"]][[name]] <- list(type="slice", low=low, high=high, col=col, rCol=rCol, symmetric=symmetric)
    ss[["order"]][[length(ss$order)+1]] <- name
    ssm <- putSS(ssm, ss)
    return(ssm)
  }

  # Transparent thresholding path
  if (!is.null(thresholdVolume) && is.null(threshold)) {
    stop("'threshold' must be specified when 'thresholdVolume' is given")
  }
  if (!is.numeric(threshold) || !(length(threshold) %in% 1:2) || any(!is.finite(threshold))) {
    stop("'threshold' must be one positive finite number or a length-2 finite numeric vector c(low, high)")
  }
  if (length(threshold) == 1L) {
    if (threshold <= 0) stop("'threshold' must be > 0")
    t_low <- 0
    t_high <- as.numeric(threshold)
  } else {
    t_low <- as.numeric(threshold[1L])
    t_high <- as.numeric(threshold[2L])
    if (t_low < 0 || t_low > t_high || t_high <= 0) {
      stop("'threshold' of length 2 must satisfy 0 <= threshold[1] <= threshold[2] and threshold[2] > 0")
    }
  }

  if (!is.logical(symmetric) || length(symmetric) != 1L || is.na(symmetric)) {
    stop("'symmetric' must be TRUE or FALSE")
  }

  if (!is.null(thresholdVolume)) {
    validateVolume(thresholdVolume)
    if (!is.numeric(thresholdVolume)) {
      stop("'thresholdVolume' must be a numeric 3D array")
    }
    if (!identical(dim(thresholdVolume), dim(volume))) {
      stop("'thresholdVolume' must have the same dimensions as 'volume'")
    }
  }

  if (is.character(volume) && is.null(thresholdVolume)) {
    stop("Cannot use 'threshold' on a colour volume without a numeric 'thresholdVolume'")
  }

  fadeFn <- resolveFade(fade)

  alphaCeiling <- if (is.null(alpha)) 1 else alpha
  if (!is.numeric(alphaCeiling) || length(alphaCeiling) != 1L ||
      !is.finite(alphaCeiling) || alphaCeiling < 0 || alphaCeiling > 1) {
    stop("'alpha' must be one finite number between 0 and 1")
  }

  checkLimit <- function(x, arg) {
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || !is.finite(x))) {
      stop("'", arg, "' must be one finite number")
    }
  }
  checkLimit(low, "low")
  checkLimit(high, "high")

  dualCoded <- !is.null(thresholdVolume)
  if (!dualCoded) {
    if (is.null(low)) low <- 0
    if (isTRUE(symmetric)) {
      if (low < 0) stop("'low' must be >= 0 when 'symmetric' is TRUE")
      if (is.null(high)) {
        q98 <- getRange(abs(volume), 0, NULL)[2]
        high <- max(q98, t_high)
      } else if (high < t_high) {
        stop("'high' (", high, ") must be >= the upper threshold (", t_high, ")")
      }
      if (low > high) stop("'low' must be <= 'high' when 'symmetric' is TRUE")
      scaleMode <- "symmetric"
    } else {
      if (is.null(high)) {
        q98 <- getRange(volume, low, NULL)[2]
        high <- max(q98, t_high)
        if (low > high) stop("'low' must be <= 'high'")
      }
      if ((low < 0 && high > 0) || (low > 0 && high < 0)) {
        scaleMode <- "diverging"
        if (max(abs(low), abs(high)) < t_high) {
          stop("max(abs(low), abs(high)) must be >= the upper threshold (", t_high, ")")
        }
      } else if (low <= 0 && high <= 0) {
        scaleMode <- "negative"
        if (max(abs(low), abs(high)) < t_high) {
          stop("max(abs(low), abs(high)) must be >= the upper threshold (", t_high, ")")
        }
      } else {
        scaleMode <- "positive"
        if (high >= low) {
          if (high < t_high) {
            stop("'high' (", high, ") must be >= the upper threshold (", t_high, ")")
          }
        } else {
          if (max(low, high) < t_high) {
            stop("max(low, high) must be >= the upper threshold (", t_high, ")")
          }
        }
      }
    }
    if (isTRUE(low == high)) {
      warning("low and high are both ", low, ", so the colour scale has only one ",
              "value: voxels at or above it get the first colour of the scale.",
              call. = FALSE)
    }
  } else {
    if (is.character(volume)) {
      low <- NA
      high <- NA
      scaleMode <- "character"
    } else {
      if (isTRUE(symmetric)) {
        if (is.null(low)) low <- 0
        if (low < 0) stop("'low' must be >= 0 when 'symmetric' is TRUE")
        r <- getRange(abs(volume), low, high)
        low <- r[1]; high <- r[2]
        if (low > high) stop("'low' must be <= 'high' when 'symmetric' is TRUE")
        scaleMode <- "symmetric"
      } else {
        r <- getRange(volume, low, high)
        low <- r[1]; high <- r[2]
        if ((low < 0 && high > 0) || (low > 0 && high < 0)) {
          scaleMode <- "diverging"
        } else if (low <= 0 && high <= 0) {
          scaleMode <- "negative"
        } else {
          scaleMode <- "positive"
        }
      }
      if (isTRUE(low == high)) {
        warning("low and high are both ", low, ", so the colour scale has only one ",
                "value: voxels at or above it get the first colour of the scale.",
                call. = FALSE)
      }
    }
  }

  sliceList <- list()
  counter <- 1
  sliceDims <- seriesSliceDims(ss, volume)
  for (i in 1:ss$nrow) {
    for (j in 1:ss$ncol) {
      sliceList[[counter]] <- sliceThresholdImage(
        volume, ss$dimension,
        slice = ss$slices[counter],
        low = low, high = high, col = col,
        symmetric = symmetric, rCol = rCol,
        alphaCeiling = alphaCeiling,
        thresholdVolume = thresholdVolume,
        t_low = t_low, t_high = t_high,
        fadeFn = fadeFn, scaleMode = scaleMode,
        interpolate = interpolate,
        rotate = ss$rotate %||% 0,
        flip = ss$flip %||% "none",
        vp = viewport(layout.pos.row = i,
                      layout.pos.col = j,
                      xscale = c(0, sliceDims[1]),
                      yscale = c(0, sliceDims[2]))
      )
      counter <- counter + 1
    }
  }
  ss[[name]] <- sliceList
  ss[["legendInfo"]][[name]] <- list(
    type = "slice",
    low = low,
    high = high,
    col = col,
    rCol = rCol,
    symmetric = symmetric,
    threshold = c(t_low, t_high),
    fadeFn = fadeFn,
    alphaCeiling = alphaCeiling,
    dualCoded = dualCoded,
    scaleMode = scaleMode
  )
  ss[["order"]][[length(ss$order) + 1]] <- name
  ssm <- putSS(ssm, ss)
  return(ssm)
}


#' Add contours to a slice series
#'
#' Adds contours to every slice in the series, with control over the contour
#' levels and attributes.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param volume 3D matrix representing the volume from which to obtain contours
#' @param levels A vector of levels at which to draw the contours. Give either
#'   \code{levels} or \code{labels}, not both.
#' @param col The colour for the contours. Can be a single value, in which case
#'   all levels will use the same colour, or a vector if different colours for
#'   different levels are desired. Default is red.
#' @param lty The line type for the contours. Can be a single value, in which case
#'   all levels will use the same line type, or a vector if different line types for
#'   different levels are desired. Default is 1.
#' @param lwd The line width for the contours. Can be a single value, in which case
#'   all levels will use the same line width, or a vector if different line widths for
#'   different levels are desired. Default is 1.
#' @param name An optional name. It must be different from the names of the
#'   other layers in the slice series. With no name, the first contours layer
#'   of a series is named \code{"contours"} and each later one gets a unique
#'   name.
#' @param labels An optional vector of label values to contour, for atlas or
#'   segmentation volumes. Voxels whose value is in \code{labels} are turned
#'   into a binary mask and the contour is drawn at its boundary. Give either
#'   \code{levels} or \code{labels}, not both.
#'
#' @return The slices series for continuation down the pipe.
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   contours(abs(v$stats), levels = c(4, 7), lwd = 2, lty = c(3, 1), col = "green") %>%
#'   legend("|t|") %>%
#'   draw()
#'
#' # outline label 2 (white matter) of a volume of labels
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   contours(v$labels, labels = 2, col = "magenta") %>%
#'   legend("white matter") %>%
#'   draw()
contours <- function(ssm, volume, levels=NULL, col="red", lty=1, lwd=1, name="contours", labels=NULL) {
  if (!is.null(labels) && !is.null(levels)) stop("Cannot specify both 'levels' and 'labels'")
  if (is.null(labels) && is.null(levels)) stop("Must specify either 'levels' or 'labels'")
  name <- layerName(ssm, if (missing(name)) NULL else name, "contours")
  ss <- getSS(ssm)
  ss <- makeSlices(ss, volume)   # checks the volume before it is used below
  if (!is.null(labels)) {
    volume <- array(as.integer(volume %in% labels), dim = dim(volume))
    levels <- 0.5
  }
  sliceList <- list()
  counter <- 1
  sliceDims <- seriesSliceDims(ss, volume)
  for (i in 1:ss$nrow) {
    for (j in 1:ss$ncol) {
      sliceList[[counter]] <- sliceContours(volume, ss$dimension,levels = levels, col=col, lty=lty, lwd=lwd,
                                         slice=ss$slices[counter],
                                         rotate = ss$rotate %||% 0,
                                         flip = ss$flip %||% "none",
                                         vp=viewport(layout.pos.row = i,
                                                     layout.pos.col = j,
                                                     xscale=c(0, sliceDims[1]),
                                                     yscale=c(0, sliceDims[2])))
      counter <- counter+1
    }
  }
  ss[[name]] <- sliceList
  ss[["order"]][[length(ss$order)+1]] <- name
  ss[["legendInfo"]][[name]] <- list(type="contour", levels=levels, col=col, lty=lty, lwd=lwd,
                                     labels=labels)
  ssm <- putSS(ssm, ss)
  return(ssm)
}


#' Add a slice indicator
#'
#' Adds an indicator of the slices used in the slice series, displayed on top of
#' an anatomy slice.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param volume 3D matrix representing the volume from which to draw the
#'   background slice.
#' @param low Inclusive low end of colour for background slice.
#' @param high Inclusive high end of colour for background slice.
#' @param dimension Dimension to use for background slice. Will pick sensible
#'   default if NULL.
#' @param slice Slice number to use for background slice. Will pick sensible
#'   default if NULL.
#' @param col Colour of the background slice. Defaults to gray.
#' @param lineColour The colour of the slice indicator lines. Defaults to green.
#'
#' @return The ssm object augmented with a sliceIndicator
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   anatomySliceIndicator(v$anatomy, 30, 95) %>%
#'   draw()
anatomySliceIndicator <- function(ssm, volume, low, high, dimension=NULL,
                                  slice=NULL, col=gray.colors(255, start=0),
                                  lineColour="green") {
  validateVolume(volume)
  defDS <- sliceIndicatorDefaultDimensionAndSlice(ssm, volume)
  if (is.null(dimension)) dimension <- defDS[[1]]
  if (is.null(slice)) slice <- defDS[[2]]

  indVP <- setupSliceIndicatorVP(volume, dimension)
  indSlice <- sliceImage(volume, dimension,slice, low, high, col=col, vp=indVP)
  return(sliceIndicator(ssm, volume, dimension, indSlice, indVP, lineColour))
}


#' Add a slice indicator
#'
#' Adds an indicator of the slices used in the slice series, displayed on top of
#' one or more contours.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param volume 3D matrix representing the volume from which to draw the
#'   contours.
#' @param levels Levels at which to draw contours - a single number or a vector.
#' @param dimension Dimension to use for contours. Will pick sensible
#'   default if NULL.
#' @param slice Slice number to use for contours. Will pick sensible
#'   default if NULL.
#' @param col The colour(s) for the contour(s). Defaults to red.
#' @param lty The line type(s) for the contour(s). Defaults to 1.
#' @param lwd The line width(s) for the contour(s). Defaults to 1.
#' @param lineColour The colour for the slice indicator lines. Defaults to black.
#'
#' @return The ssm augmented with a contour slice indication
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   contourSliceIndicator(v$anatomy, levels = c(55, 85), col = "gray30") %>%
#'   draw()
contourSliceIndicator <- function(ssm, volume, levels, dimension=NULL, slice=NULL, col="red", lty=1, lwd=1, lineColour="black") {
  validateVolume(volume)
  defDS <- sliceIndicatorDefaultDimensionAndSlice(ssm, volume)
  if (is.null(dimension)) dimension <- defDS[[1]]
  if (is.null(slice)) slice <- defDS[[2]]


  indVP <- setupSliceIndicatorVP(volume, dimension)
  indContour <- sliceContours(volume, dimension,levels = levels, col=col, lty=lty, lwd=lwd,
                              slice=slice, vp=indVP)
  return(sliceIndicator(ssm, volume, dimension, indContour, indVP, lineColour))
}

setupSliceIndicatorVP <- function(volume, dimension) {
  sliceDims <- dim(volume)[-dimension]
  indVP <- viewport(layout.pos.row = 1,
                    layout.pos.col = 1,
                    xscale = c(0, sliceDims[1]),
                    yscale = c(0, sliceDims[2]))
  return(indVP)
}

sliceIndicatorDefaultDimensionAndSlice <- function(ssm, volume) {
  ss <- getSS(ssm)
  if (ss$dimension %in% c(2,3)) {
    d <- 1
  } else {
    d <- 2
  }

  dims <- dim(volume)
  s <- ceiling(dims[d]/2)
  return(list(d,s))

}

sliceIndicator <- function(ssm, volume, dimension, bgGrob, indVP, lineColour="green") {
  ss <- getSS(ssm)
  # an indicator can come before the first layer; the slices are needed here
  if (is.null(ss$slices)) ss <- makeSlices(ss, volume)
  if (dimension == ss$dimension) {
    stop("sliceIndicator dimension cannot be equal to sliceSeries dimension")
  }
  sliceDims <- dim(volume)[-dimension]
  # physical proportions of the indicator slice (lines stay in voxel units)
  cell <- sliceDims * (ss$voxelSize %||% c(1, 1, 1))[-dimension]
  overVP <- viewport(layout = grid.layout(1, 1, widths = cell[1],
                                          heights = cell[2],
                                          respect = TRUE))
  lineList <- list()
  counter <- 1
  for (i in 1:ss$nrow) {
    for (j in 1:ss$ncol) {
      # a line through the centre of the slice's voxels (slice s fills native
      # coordinates s-1 to s), on the same side as the flipped image
      if ( (ss$dimension == 2 && dimension == 1) ||
           (ss$dimension == 1) ) {
        xd <- c(rep(ss$slices[counter] - 0.5, 2))
        yd <- c(0,sliceDims[2])
      } else {
        xd <- c(0, sliceDims[1])
        yd <- flipNativeY(c(rep(ss$slices[counter] - 0.5, 2)), sliceDims[2])
      }
      lineList[[counter]] <- linesGrob(x = xd,
                                       y = yd,
                                       default.units = "native",
                                       vp=indVP, gp=gpar(col=lineColour))
      counter <- counter+1
    }
  }
  ss[["sliceIndicator"]] <- gTree(vp=overVP, children=do.call(gList, c(bgGrob, lineList)))
  ssm <- putSS(ssm, ss)
  return(ssm)
}

assembleLegends <- function(ss, gp = gpar()) {

  if (length(ss$legendOrder) == 0) return(NULL)

  nrows <- (length(ss$legendOrder)*2)-1
  widthSize <- c(rbind(rep(1, length(ss$legendOrder)),
                       rep(0.2, length(ss$legendOrder))))

  widthUnits <- c(rbind(rep("null", length(ss$legendOrder)),
                        rep("lines", length(ss$legendOrder))))

  widthSize <- widthSize[1:(length(widthSize)-1)]
  widthUnits <- widthUnits[1:(length(widthUnits)-1)]

  legendViewport <- viewport(layout=grid.layout(nrow=nrows,
                                                ncol=1, heights=unit(widthSize, widthUnits)))
  legendGrobs <- list()
  for (i in seq_along(ss$legendOrder)) {
    li <- ss$legendInfo[[ss$legendOrder[[i]]]]
    if (li$type == "slice") {
      if (!is.null(li$threshold) && isTRUE(li$dualCoded)) {
        gl <- gList(sliceThresholdLegend2D(li, colWidth = unit(3, "lines"), gp = gp))
      } else if (!is.null(li$threshold)) {
        gl <- gList(sliceThresholdLegend1D(li, colWidth = unit(1, "lines"), gp = gp))
      } else {
        gl <- gList(sliceLegendGrob(li$low, li$high, li$col,
                                    li$rCol, li$symmetric,
                                    colWidth = unit(1, "lines"),
                                    description = li$description, gp = gp,
                                    digits = li$digits %||% 3,
                                    bg = if (isTRUE(li$bgExplicit)) li$bg else NULL))
      }
    } else if (li$type == "contour") {
      gl <- gList(contourLegendGrob(levels=contourLegendLevels(li), col=li$col, lty=li$lty, lwd=li$lwd,
                                    description=li$description, gp = gp))
    }

    legendGrobs[[i]] <- gTree(vp=viewport(layout.pos.row = (i*2)-1, x=1),
                              children=gl)
  }

  gTree(vp=legendViewport, children=do.call(gList, legendGrobs))
}

hasSidePanel <- function(ss) length(ss$legendOrder) > 0 || !is.null(ss$sliceIndicator)

# The side panel next to a slice series: the slice indicator in the top 15% and
# the legends underneath. Either part can be absent.
assembleSidePanel <- function(ss, gp = gpar()) {
  legends <- assembleLegends(ss, gp)
  if (is.null(ss$sliceIndicator)) return(legends)
  children <- list(gTree(vp=viewport(layout.pos.row = 1), children=gList(ss$sliceIndicator)))
  if (!is.null(legends))
    children <- c(children, list(gTree(vp=viewport(layout.pos.row = 2), children=gList(legends))))
  gTree(vp=viewport(layout=grid.layout(nrow=2, ncol=1, heights=unit(c(0.15, 0.85), "null"))),
        children=do.call(gList, children))
}

grobifySliceSeries <- function(ss, sliceBg = "black") {
  if (!is.null(sliceBg) && length(sliceBg) != 1)
    stop("'sliceBg' must be one colour, NA, or NULL")
  # the background behind the slices; NULL or NA for none
  grobList <- if (is.null(sliceBg) || is.na(sliceBg)) list()
              else list(rectGrob(gp = gpar(col = NA, fill = sliceBg)))

  for (layer in ss$order) {
    grobList <- c(grobList, ss[[layer]])
  }

  gTree(children=do.call(gList, grobList), vp=ss$seriesVP)
}

# every slice series must have a layer before it can be drawn or measured; a
# slice indicator alone is not enough
checkHasLayers <- function(ssm) {
  for (i in seq_along(ssm$ssl)) {
    if (length(ssm$ssl[[i]]$order) == 0)
      stop("Slice series ", i, " has no layers. Add anatomy(), overlay() or ",
           "contours() after sliceSeries().")
  }
}

#' Turn the slice series into grobs
#'
#' Takes the slice series, creates grobs where necessary, and returns a gTree.
#' Can then be incorporated into other grid functions.
#'
#' @param ssm The slice series
#' @param layout Whether to lay out by \code{"column"} (the default) or by
#'   \code{"row"}.
#' @param titlePars A `gpar` list configuring text grobs when generating titles.
#' useful for setting e.g. `fontsize` and `col`
#' @param legendPars A `gpar` list configuring text grobs when generating legends
#' useful for setting e.g. `fontsize` and `col`
#' @param bgCol Either NULL or a string indicating what colour the figure background
#' should be.
#' @param sliceBg The colour of the rectangle behind the slices of each slice
#'   series. Defaults to \code{"black"}. Use \code{NA} or \code{NULL} for no
#'   rectangle, so that \code{bgCol} (or the page) shows around and through
#'   the slices.
#' 
#' @return A gTree object with the figure, to be drawn with [grid::grid.draw()]
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' g <- sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   anatomySliceIndicator(v$anatomy, 30, 95) %>%
#'   grobify()
#' grid::grid.newpage()
#' grid::grid.draw(g)
grobify <- function(ssm, layout="column", titlePars = gpar(), legendPars = gpar(), bgCol = NULL,
                    sliceBg = "black") {
  checkHasLayers(ssm)
  layout <- match.arg(layout, c("column", "row"))
  if (layout=="column") grobifyByColumn(ssm, titlePars, legendPars, bgCol, sliceBg)
  else grobifyByRow(ssm, titlePars, legendPars, bgCol, sliceBg)
}

grobifyByRow <- function(ssm, titlePars = gpar(), legendPars = gpar(), bgCol = NULL,
                         sliceBg = "black") {
  nseries <- length(ssm$ssl)
  sides <- sapply(ssm$ssl, function(x) if (length(x$title) > 0) x$titleSide %||% "right" else NA_character_)
  haveLeft <- any(sides == "left", na.rm = TRUE)
  haveRight <- any(sides == "right", na.rm = TRUE)
  haveLegends <- any(sapply(ssm$ssl, hasSidePanel))

  # columns, each present only when some series needs it: [left title] slices [right title] [legend]
  sliceCol <- 1 + haveLeft
  rightCol <- sliceCol + 1
  legendCol <- sliceCol + haveRight + 1
  ncol <- sliceCol + haveRight + haveLegends
  widths <- c(if (haveLeft) 0.1,
              1 - 0.1 * (haveLeft + haveRight) - 0.2 * haveLegends,
              if (haveRight) 0.1,
              if (haveLegends) 0.2)

  gs <- list()
  for (i in 1:nseries) {
    ss <- ssm$ssl[[i]]
    gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.row = i, layout.pos.col = sliceCol),
                                children=gList(grobifySliceSeries(ss, sliceBg)))
    if (!is.na(sides[i])) {
      gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.row = i,
                                              layout.pos.col = if (sides[i] == "left") 1 else rightCol),
                                  children=gList(textGrob(ss$title, rot=90, gp = titlePars)))
    }
    if (hasSidePanel(ss)) {
      # a global legend spans every row of the figure
      rows <- if (isTRUE(ss$legendGlobal)) 1:nseries else i
      gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.row = rows, layout.pos.col = legendCol),
                                  children=gList(assembleSidePanel(ss, gp = legendPars)))
    }
  }

  if(!is.null(bgCol))
    gs <- c(list(rectGrob(gp = gpar(col = NA, fill = bgCol))), gs)

  vA <- viewport(layout = grid.layout(nseries, ncol, widths = widths))

  return(gTree(children=do.call(gList, gs), vp=vA))
}

grobifyByColumn <- function(ssm, titlePars = gpar(), legendPars = gpar(), bgCol = NULL,
                            sliceBg = "black") {
  nseries <- length(ssm$ssl)

  gs <- list()
  widths = list()


  # allow for an extra row if there are any titles present
  haveTitles <- any(sapply(ssm$ssl, function(x) length(x$title))>0)
  row <- 1
  heights <- unit(1, "null")
  if (haveTitles) {
    row <- 2
    heights <- unit.c(unit(1, "lines"), heights)
  }

  # go through all sliceSeries
  j <- 1 # counter of which column is being worked on
  for (i in 1:nseries) {
    # add a title as a textGrob if title is present
    if (length(ssm$ssl[[i]]$title) > 0) {
      gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.col = j, layout.pos.row = 1),
                                  children=gList(textGrob(ssm$ssl[[i]]$title, gp = titlePars)))
    }
    # add the slices
    gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.col = j, layout.pos.row = row),
                     children=gList(grobifySliceSeries(ssm$ssl[[i]], sliceBg)))
    widths[[j]] <- unit(1, "null")
    j <- j+1
    # add the legend(s) and/or indicator if present
    if (hasSidePanel(ssm$ssl[[i]])) {
      gs[[length(gs)+1]] <- gTree(vp=viewport(layout.pos.col = j, layout.pos.row = row),
                       children=gList(assembleSidePanel(ssm$ssl[[i]], gp = legendPars)))
      widths[[j]] <- legendWidth(ssm$ssl[[i]], legendPars)
      j <- j+1
    }
  }

  if(!is.null(bgCol))
      gs <- c(list(rectGrob(gp = gpar(col = NA, fill = bgCol))), gs)
  
  # create the viewport and assemble the list of grobs
  vA <- viewport(layout = grid.layout(row, j-1,
                                      widths = do.call(unit.c, widths),
                                      heights=heights))
  return(gTree(children=do.call(gList, gs), vp=vA))

}

#' Draw a slice series figure
#'
#' Renders the slice series to the current graphics device. Opens a new page and
#' draws the assembled figure including all slice series, overlays, contours,
#' legends, and titles.
#'
#' @param ssm The slice series info, usually passed along the pipe and specified
#'   by the user
#' @param layout Either \code{"column"} (the default) or \code{"row"}: how to
#'   lay out the figure.
#' @param ... Other arguments for \code{\link{grobify}}, such as
#'   \code{titlePars}, \code{legendPars}, \code{bgCol} and \code{sliceBg}.
#'
#' @return invisible NULL
#' @export
#'
#' @examples
#' v <- exampleVolumes()
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   overlay(v$stats, low = 3, high = 8, symmetric = TRUE) %>%
#'   legend("t-statistics") %>%
#'   draw()
#'
#' # a white page with no black rectangle behind the slices
#' sliceSeries(nrow = 1, ncol = 4, begin = 34, end = 88) %>%
#'   anatomy(v$anatomy, low = 30, high = 95) %>%
#'   draw(sliceBg = NA)
draw <- function(ssm, layout="column", ...) {
  grid.newpage()
  # a small margin so that labels at the figure edge are not flush with the page
  grid.draw(gTree(children=gList(grobify(ssm, layout=layout, ...)),
                  vp=viewport(width = 0.95, height = 0.95)))
  invisible(NULL)
}
