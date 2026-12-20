# Device size that fits a figure without padding

Each slice series keeps the aspect ratio of its slices, so on a device
of another shape the slices are centred and the rest of their area shows
the slice background. `figureSize()` calculates the device width (or
height) that makes the slices fill their area, for the device height (or
width) that you give.

## Usage

``` r
figureSize(
  ssm,
  width = NULL,
  height = NULL,
  layout = "column",
  legendPars = gpar()
)
```

## Arguments

- ssm:

  The slice series, as it would be given to
  [`draw`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md).

- width, height:

  Give one of the two, in inches. The function returns the other one.

- layout:

  `"column"` (the default) or `"row"`, as for
  [`draw`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md).

- legendPars:

  The `gpar` list that you give to
  [`draw`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md)
  or
  [`grobify`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/grobify.md);
  the width of a legend depends on its font size.

## Value

A named vector `c(width = , height = )` in inches, for example for
[`pdf()`](https://rdrr.io/r/grDevices/pdf.html), or multiplied by a
resolution for [`png()`](https://rdrr.io/r/grDevices/png.html).

## Details

The calculation follows the layout of
[`grobify`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/grobify.md)
and the 5% margin of
[`draw`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md).
In column layout the series have equal widths, so when their slices have
different aspect ratios the tallest series sets the height and the
others have some padding. In row layout the series have equal heights,
so the widest series sets the width. Legends are measured with the font
size of `legendPars`.

## Examples

``` r
v <- exampleVolumes()
fig <- sliceSeries(nrow = 2, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics")
size <- figureSize(fig, width = 7)
size
#>    width   height 
#> 7.000000 3.078947 
f <- tempfile(fileext = ".pdf")
pdf(f, width = size["width"], height = size["height"])
draw(fig)
dev.off()
#> agg_record_18a81c336618 
#>                       2 
unlink(f)
```
