# Turn the slice series into grobs

Takes the slice series, creates grobs where necessary, and returns a
gTree. Can then be incorporated into other grid functions.

## Usage

``` r
grobify(
  ssm,
  layout = "column",
  titlePars = gpar(),
  legendPars = gpar(),
  bgCol = NULL,
  sliceBg = "black"
)
```

## Arguments

- ssm:

  The slice series

- layout:

  Whether to lay out by `"column"` (the default) or by `"row"`.

- titlePars:

  A `gpar` list configuring text grobs when generating titles. useful
  for setting e.g. `fontsize` and `col`

- legendPars:

  A `gpar` list configuring text grobs when generating legends useful
  for setting e.g. `fontsize` and `col`

- bgCol:

  Either NULL or a string indicating what colour the figure background
  should be.

- sliceBg:

  The colour of the rectangle behind the slices of each slice series.
  Defaults to `"black"`. Use `NA` or `NULL` for no rectangle, so that
  `bgCol` (or the page) shows around and through the slices.

## Value

A gTree object with the figure, to be drawn with
[`grid::grid.draw()`](https://rdrr.io/r/grid/grid.draw.html)

## Examples

``` r
v <- exampleVolumes()
g <- sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  anatomySliceIndicator(v$anatomy, 600, 1400) %>%
  grobify()
grid::grid.newpage()
grid::grid.draw(g)
```
