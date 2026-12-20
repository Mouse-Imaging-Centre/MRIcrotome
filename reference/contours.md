# Add contours to a slice series

Adds contours to every slice in the series, with control over the
contour levels and attributes.

## Usage

``` r
contours(
  ssm,
  volume,
  levels = NULL,
  col = "red",
  lty = 1,
  lwd = 1,
  name = "contours",
  labels = NULL
)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- volume:

  3D matrix representing the volume from which to obtain contours

- levels:

  A vector of levels at which to draw the contours. Give either `levels`
  or `labels`, not both.

- col:

  The colour for the contours. Can be a single value, in which case all
  levels will use the same colour, or a vector if different colours for
  different levels are desired. Default is red.

- lty:

  The line type for the contours. Can be a single value, in which case
  all levels will use the same line type, or a vector if different line
  types for different levels are desired. Default is 1.

- lwd:

  The line width for the contours. Can be a single value, in which case
  all levels will use the same line width, or a vector if different line
  widths for different levels are desired. Default is 1.

- name:

  An optional name. It must be different from the names of the other
  layers in the slice series. With no name, the first contours layer of
  a series is named `"contours"` and each later one gets a unique name.

- labels:

  An optional vector of label values to contour, for atlas or
  segmentation volumes. Voxels whose value is in `labels` are turned
  into a binary mask and the contour is drawn at its boundary. Give
  either `levels` or `labels`, not both.

## Value

The slices series for continuation down the pipe.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  contours(abs(v$stats), levels = c(3, 5), lwd = 2, lty = c(3, 1), col = "green") %>%
  legend("|t|") %>%
  draw()


# outline label 1 (dark tissue) of a volume of labels
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  contours(v$labels, labels = 1, col = "magenta") %>%
  legend("dark tissue") %>%
  draw()
```
