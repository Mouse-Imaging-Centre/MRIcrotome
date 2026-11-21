# MRIcrotome

MRIcrotome provides tools to create publication-ready figures from 3D
volumes such as MRI data. It uses a pipe-based interface built on R's
`grid` graphics system to build up slice series with anatomy underlays,
statistical overlays, contours, legends, and titles.

## Installation

Install MRIcrotome from GitHub:

```r
# install.packages("remotes")
remotes::install_github("Mouse-Imaging-Centre/MRIcrotome")
```

MRIcrotome draws plain R arrays, so it does not need
[RMINC](https://github.com/Mouse-Imaging-Centre/RMINC). It is the plotting
partner of RMINC: to draw MINC files, install RMINC (which needs the MINC
toolkit) and read the volumes with `mincArray(mincGetVolume(...))`.

## Usage

For a full tutorial with rendered figures, see the
[vignette](https://mouse-imaging-centre.github.io/MRIcrotome/articles/figures.html)
on the [package website](https://mouse-imaging-centre.github.io/MRIcrotome/),
or run `vignette("figures", package = "MRIcrotome")` after installation.

MRIcrotome is designed to be used with pipes. A typical workflow starts with
`sliceSeries()`, adds layers such as `anatomy()`, `overlay()`, or
`contours()`, optionally adds `legend()` and `addtitle()`, and finishes with
`draw()`. Both the magrittr pipe (`%>%`) and the R 4.1+ native pipe (`|>`)
are supported.

```r
library(MRIcrotome)
library(grid)

# Simple anatomy display
sliceSeries(nrow = 1, begin = 200, end = 300) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  draw()
```

### Overlays and legends

```r
sliceSeries(nrow = 5, ncol = 5, begin = 100, end = 350) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()
```

### Multiple slice series with titles

```r
sliceSeries(nrow = 8, begin = 100, end = 350) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  addtitle("Anatomy") %>%
  sliceSeries() %>%
  anatomy() %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw()
```

### Contours

```r
sliceSeries(nrow = 1, begin = 200, end = 300) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  contours(abs(stats), levels = c(3, 5), lwd = 2, lty = c(3, 1), col = "green") %>%
  legend("Most sig.") %>%
  draw()
```

### Slice indicators

```r
sliceSeries(nrow = 5, begin = 150, end = 250) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE, alpha = 0.5) %>%
  legend("t-statistics") %>%
  anatomySliceIndicator(anatVol, 700, 1400) %>%
  draw()
```

### Slice order and orientation

Slices are taken along `dimension` from `begin` to `end`, so swap the two
(or pass `slices` explicitly) to show the series in the opposite order:

```r
sliceSeries(nrow = 1, ncol = 5, begin = 300, end = 200) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  draw()
```

In each slice the first remaining axis of the array runs left to right, and
the second runs up the page, so a coronal slice (`dimension = 2`) shows axis 1
across and axis 3 up. By default the up axis is reversed before drawing, as
RMINC does, so the highest index is at the top and the axis reads bottom to
top. Set `options(RMINC_flip_image = FALSE)` to keep the array order, which
puts index 1 at the top and makes the axis read top to bottom.

To rotate or mirror the slices themselves, use the `rotate` (0, 90, 180 or
270 degrees counterclockwise) and `flip` (`"horizontal"` or `"vertical"`)
arguments of `sliceSeries()`. They apply to every layer of the series, so
anatomy, overlays and contours stay aligned, and they carry over to later
series in the pipe:

```r
sliceSeries(nrow = 1, ncol = 5, begin = 200, end = 300, rotate = 90) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  sliceSeries(flip = "horizontal") %>%   # still rotated, and mirrored
  anatomy() %>%
  draw()
```

### Using grobify for grid integration

Use `grobify()` instead of `draw()` to obtain a `gTree` object that can
be incorporated into other `grid` graphics:

```r
g <- sliceSeries(nrow = 5, begin = 150, end = 250) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  grobify()

grid.newpage()
grid.draw(g)
```

### Figure size and padding

Each slice series keeps the aspect ratio of its slices: the grid of slices is
`ncol * w` wide by `nrow * h` high, where `w` and `h` are the slice
dimensions in voxels (`dim(volume)[-dimension]`), times the voxel
separations when you give `sliceSeries(voxelSize = )`. When the device has a
different shape, the slices are centred in their cell and the rest of the
cell is filled with the black background.
To avoid that padding, size the device to the figure:

```r
d <- dim(anatVol)[-2]                     # slice dimensions for dimension = 2
nrow <- 5; ncol <- 5
png("figure.png", width = ncol * d[1], height = nrow * d[2])   # or any multiple
sliceSeries(nrow = nrow, ncol = ncol, begin = 100, end = 350) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  draw()
dev.off()
```

Legends add a few lines of width in column layout and 20% in row layout;
titles add one line of height in column layout and 10% of width in row
layout. In row layout every slice series gets one row of equal height, so
give the series the same `ncol` and similar slice dimensions when they should
line up.

`figureSize()` does this calculation for you, legends and titles included.
Give it the figure and the width (or height) that you want, in inches:

```r
fig <- sliceSeries(nrow = 5, ncol = 5, begin = 100, end = 350) %>%
  anatomy(anatVol, low = 700, high = 1400) %>%
  overlay(stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics")
size <- figureSize(fig, width = 7)
png("figure.png", width = size["width"], height = size["height"],
    units = "in", res = 300)
draw(fig)
dev.off()
```

## Key functions

| Function | Description |
|---|---|
| `sliceSeries()` | Initialize a slice series grid |
| `anatomy()` | Add anatomy underlay slices |
| `overlay()` | Add statistical or other overlay slices |
| `contours()` | Add contour lines |
| `legend()` | Add a colour-bar or contour legend |
| `addtitle()` | Add a title to a slice series |
| `draw()` | Render the figure to the current device |
| `grobify()` | Convert the figure to a `gTree` for grid integration |
| `figureSize()` | Device size that fits the figure without padding |
| `anatomySliceIndicator()` | Add an anatomy-based slice position indicator |
| `contourSliceIndicator()` | Add a contour-based slice position indicator |

`library(MRIcrotome)` masks `graphics::legend()`. To add a legend to a base
graphics plot in the same session, call `graphics::legend()`.

## Requirements

CI checks MRIcrotome on R 4.1 and later, on Linux, macOS and Windows. R 4.1
is the oldest version that the current releases of purrr (an import) and
testthat (for the tests) support. The package code itself uses nothing newer
than R 2.10, which `DESCRIPTION` gives as the minimum because the example
data is compressed with xz. On an older R, an older purrr from the CRAN
archive can work, but it is not checked.

## License

BSD 3-Clause. See the `DESCRIPTION` file for details.
