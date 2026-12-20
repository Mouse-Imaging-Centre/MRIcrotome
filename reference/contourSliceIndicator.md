# Add a slice indicator

Adds an indicator of the slices used in the slice series, displayed on
top of one or more contours.

## Usage

``` r
contourSliceIndicator(
  ssm,
  volume,
  levels,
  dimension = NULL,
  slice = NULL,
  col = "red",
  lty = 1,
  lwd = 1,
  lineColour = "black"
)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- volume:

  3D matrix representing the volume from which to draw the contours.

- levels:

  Levels at which to draw contours - a single number or a vector.

- dimension:

  Dimension to use for contours. Will pick sensible default if NULL.

- slice:

  Slice number to use for contours. Will pick sensible default if NULL.

- col:

  The colour(s) for the contour(s). Defaults to red.

- lty:

  The line type(s) for the contour(s). Defaults to 1.

- lwd:

  The line width(s) for the contour(s). Defaults to 1.

- lineColour:

  The colour for the slice indicator lines. Defaults to black.

## Value

The ssm augmented with a contour slice indication

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  contourSliceIndicator(v$anatomy, levels = 1030, col = "gray30") %>%
  draw()
```
