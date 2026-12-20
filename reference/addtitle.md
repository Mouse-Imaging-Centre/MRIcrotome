# Add a title to a slice series

Add a title to a slice series

## Usage

``` r
addtitle(ssm, title, side = "right")
```

## Arguments

- ssm:

  The slice series info, usually passed along the pipe and specified by
  the user

- title:

  The text that will be used for the title.

- side:

  Which side of the slices to put the title on in row layout
  (`draw(layout = "row")`): `"right"` (default) or `"left"`. Ignored in
  column layout, where titles go above the slices.

## Value

The slices series for continuation down the pipe.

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
```
