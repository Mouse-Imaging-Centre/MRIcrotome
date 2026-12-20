# Initialize a slice series

Starts a new slices series, sets dimensions, slices to use, and rows and
columns.

## Usage

``` r
sliceSeries(
  ssm = NULL,
  slices = NULL,
  nrow = NULL,
  ncol = NULL,
  dimension = NULL,
  begin = NULL,
  end = NULL,
  rotate = NULL,
  flip = NULL,
  voxelSize = NULL
)
```

## Arguments

- ssm:

  Provided as part of an ongoing pipe, not usually specified by user

- slices:

  A vector of integers representing which slices to use. Can be NULL, in
  which case nrow and ncol together with begin and end are used. If you
  give `slices` and only one of `nrow` or `ncol`, the other is
  calculated from the number of slices. If you give neither, the slices
  go in one row (or in the rows of the previous series).

- nrow:

  Rows in the slice series. If NULL and `slices` is given, calculated
  from the number of slices (or 1 if `ncol` is also NULL). Otherwise set
  to 1 if NULL and `ncol` is specified.

- ncol:

  Columns in the slice series. If NULL and `slices` is given, calculated
  from the number of slices. Otherwise set to 1 if NULL and `nrow` is
  specified.

- dimension:

  Dimension as integer (1, 2, or 3) for slice series.

- begin:

  First slice. Can be NULL if slices explicitly specified.

- end:

  Last slice. Can be NULL if slices explicitly specified. A negative
  value counts back from the last slice of the volume, as in RMINC's
  `mincPlotSliceSeries()`: the last slice is
  `dim(volume)[dimension] + end`, so `begin = 11, end = -10` leaves out
  10 slices at each side. A negative `end` carries over to later series
  as a negative value, so each series gets the same margin, also along a
  dimension with another number of slices. As with positive values, a
  `begin` after the end gives the slices in the opposite order (RMINC
  stops instead).

- rotate:

  Rotate each slice counterclockwise by 0 (the default), 90, 180 or 270
  degrees. For 90 and 270 the slices change from wide to tall, and the
  layout of the series follows. With `options(RMINC_flip_image = FALSE)`
  the image is drawn upside down, so the same value turns it clockwise.

- flip:

  Mirror each slice after the rotation: `"none"` (the default),
  `"horizontal"` (left and right change places) or `"vertical"` (top and
  bottom change places).

  Like the other arguments, `rotate` and `flip` carry over to later
  series in the pipe unless you give them again. They apply to each
  layer of the series (anatomy, overlays and contours), so the layers
  stay aligned. Slice indicators are not turned: they show a view along
  another dimension.

- voxelSize:

  The voxel separations along the three array dimensions, for example
  `c(0.1, 0.1, 0.5)`. With the default (NULL, which means `c(1, 1, 1)`)
  each voxel is drawn as a square. Give the separations of a volume
  whose voxels are not cubes, so that its slices and slice indicators
  are drawn with their real proportions. Only the ratios matter, so any
  unit works. Like the other arguments, it carries over to later series.
  For a MINC file read with RMINC, the separations in array order are
  `rev(abs(RMINC::minc.separation.sizes(file)))`, because `mincArray()`
  reverses the file's dimension order.

## Value

Returns the slices series info for passing along the pipe.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()


# explicit slices; ncol is calculated from their number
sliceSeries(nrow = 1, slices = c(15, 25, 35)) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  draw()


# the same slices turned a quarter turn, then mirrored
sliceSeries(nrow = 1, slices = c(15, 25, 35), rotate = 90) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  sliceSeries(flip = "horizontal") %>%
  anatomy() %>%
  draw()
```
