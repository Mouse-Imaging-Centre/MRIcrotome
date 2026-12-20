# Add overlay slices

Adds overlay slices; usually used for statistics, but can be anything.
Differs from anatomy in that the background is transparent.

## Usage

``` r
overlay(
  ssm,
  volume,
  low = NULL,
  high = NULL,
  col = defaultCol(),
  symmetric = FALSE,
  rCol = defaultRCol(),
  alpha = NULL,
  underTransparent = TRUE,
  name = NULL,
  box = FALSE,
  interpolate = TRUE
)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- volume:

  3D matrix representing the volume from which to obtain slices. Can be
  either numbers or hexadecimal colours

- low:

  Inclusive lower end of colour scale. If symmetric=TRUE, then treat
  this as an absolute value (i.e. 2 would be \>2 and \< -2). If NULL,
  the 2nd percentile of the volume (of its absolute values if
  symmetric=TRUE) is used. Ignored if volume is a matrix of
  hexadecimals.

- high:

  Inclusive upper end of colour scale. If NULL, the 98th percentile of
  the volume (of its absolute values if symmetric=TRUE) is used.

- col:

  The colour scale. Defaults to
  [`defaultCol()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/defaultCol.md),
  a red-yellow ramp that can be changed with
  `options(MRIcrotomeCol = ...)`.

- symmetric:

  Whether the colour scale is symmetric.

- rCol:

  The reverse colour scale. Used if symmetric=TRUE. Defaults to
  [`defaultRCol()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/defaultRCol.md),
  a blue-turquoise ramp that can be changed with
  `options(MRIcrotomeRcol = ...)`.

- alpha:

  Value between 0 and 1, 0 being full transparent and 1 fully opaque.

- underTransparent:

  Whether to make the under colour transparent. Defaults to TRUE.

- name:

  An optional name. It must be different from the names of the other
  layers and reserved fields of the slice series. With no name, the
  first overlay layer of a series is named `"overlay"` and each later
  one gets a unique name.

- box:

  Whether to draw a box around the overlay. Defaults to FALSE.

- interpolate:

  Logical; whether to apply linear interpolation to the overlay image
  when drawing. Set to `FALSE` for sharp boundaries (e.g., label
  overlays with discrete colours). Defaults to TRUE.

## Value

The slices series for continuation down the pipe.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()


# labels as an overlay, with sharp edges
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$labels, low = 1, high = 2, col = c("blue", "orange"),
          alpha = 0.4, interpolate = FALSE) %>%
  draw()
```
