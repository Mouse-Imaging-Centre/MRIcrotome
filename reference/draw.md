# Draw a slice series figure

Renders the slice series to the current graphics device. Opens a new
page and draws the assembled figure including all slice series,
overlays, contours, legends, and titles.

## Usage

``` r
draw(ssm, layout = "column", ...)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- layout:

  Either `"column"` (the default) or `"row"`: how to lay out the figure.

- ...:

  Other arguments for
  [`grobify`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/grobify.md),
  such as `titlePars`, `legendPars`, `bgCol` and `sliceBg`.

## Value

invisible NULL

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()


# a white page with no black rectangle behind the slices
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  draw(sliceBg = NA)
```
