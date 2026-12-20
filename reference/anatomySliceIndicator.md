# Add a slice indicator

Adds an indicator of the slices used in the slice series, displayed on
top of an anatomy slice.

## Usage

``` r
anatomySliceIndicator(
  ssm,
  volume,
  low,
  high,
  dimension = NULL,
  slice = NULL,
  col = gray.colors(255, start = 0),
  lineColour = "green"
)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- volume:

  3D matrix representing the volume from which to draw the background
  slice.

- low:

  Inclusive low end of colour for background slice.

- high:

  Inclusive high end of colour for background slice.

- dimension:

  Dimension to use for background slice. Will pick sensible default if
  NULL.

- slice:

  Slice number to use for background slice. Will pick sensible default
  if NULL.

- col:

  Colour of the background slice. Defaults to gray.

- lineColour:

  The colour of the slice indicator lines. Defaults to green.

## Value

The ssm object augmented with a sliceIndicator

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  anatomySliceIndicator(v$anatomy, 600, 1400) %>%
  draw()
```
