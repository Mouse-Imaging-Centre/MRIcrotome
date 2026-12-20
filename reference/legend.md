# Add a legend

Adds a legend based on the current slice series. Colour bars, contours,
etc., are taken from the immediately preceding element. A second
`legend()` call for the same element replaces its description and
`digits`; it does not add a second legend.

## Usage

``` r
legend(ssm, description = NULL, global = FALSE, digits = 3)
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- description:

  The text that will be used to describe the legend. Can be NULL, in
  which case the colour bar is shown without a description.

- global:

  If TRUE, and the figure is drawn with `layout = "row"`, the legend
  spans all rows as one shared legend for the whole figure instead of
  sitting beside its own slice series. In column layout a legend already
  spans the full height, so this has no effect there. All legends of a
  slice series share one side panel, so if any `legend()` call of the
  series has `global = TRUE`, the whole panel is global.

- digits:

  The smallest number of significant digits in the numbers of a colour
  bar, from 1 to 22. Defaults to 3. The numbers are formatted together
  with [`format()`](https://rdrr.io/r/base/format.html), so the
  whole-number part of a number such as 1400 is kept; but when the
  numbers differ very much in size (for example 0.0012 and 1234), R can
  use scientific notation.

## Value

The slices series for continuation down the pipe.

## Name clash with the graphics package

When MRIcrotome is attached
([`library(MRIcrotome)`](https://github.com/Mouse-Imaging-Centre/MRIcrotome)),
this `legend()` masks
[`legend`](https://rdrr.io/r/graphics/legend.html), which adds a legend
to a base graphics plot. R says so when the package is attached. To use
the base graphics function in the same session, call it as
[`graphics::legend()`](https://rdrr.io/r/graphics/legend.html). Code
that does not attach MRIcrotome can call this one as
`MRIcrotome::legend()`.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  addtitle("Anatomy") %>%
  sliceSeries() %>%
  anatomy() %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw()


# one colour bar for three views drawn as rows
sliceSeries(nrow = 1, ncol = 5, begin = 10, end = 40, dimension = 2) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  sliceSeries(dimension = 1) %>%
  anatomy() %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  sliceSeries(dimension = 3) %>%
  anatomy() %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics", global = TRUE) %>%
  draw(layout = "row")
```
