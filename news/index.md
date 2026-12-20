# Changelog

## MRIcrotome 0.3.0

This is the first release that is ready for CRAN. It contains all
changes since 0.2.0. The numbers are GitHub pull requests and issues.

### New features

- [`exampleVolumes()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/exampleVolumes.md)
  returns three volumes in one space for examples and tests: a real
  cut-out of a mouse brain MRI (from the RMINC test data, with the same
  copyright holder and licence as this package), a synthetic map of
  t-statistics, and labels that divide the image by intensity
  ([\#66](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/66)).
  All examples and the vignette now run on them
  ([\#67](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/67),
  [\#68](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/68)).
- [`sliceSeries()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/sliceSeries.md)
  has `rotate` and `flip` arguments, which turn each slice of a series.
  All layers of the series stay aligned
  ([\#71](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/71),
  from
  [\#7](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/7)).
- A negative `end` in
  [`sliceSeries()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/sliceSeries.md)
  counts back from the last slice, as in RMINC’s `mincPlotSliceSeries()`
  ([\#82](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/82),
  [\#80](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/80)).
- [`sliceSeries()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/sliceSeries.md)
  has a `voxelSize` argument, so that volumes whose voxels are not cubes
  are drawn with their real proportions, as RMINC does
  ([\#83](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/83),
  [\#81](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/81)).
- [`figureSize()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/figureSize.md)
  calculates the device size at which the slices fill their area with no
  padding
  ([\#72](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/72),
  from
  [\#10](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/10)).
- [`maskBounds()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/maskBounds.md)
  gives the first and last slice of a mask, for `begin` and `end`
  ([\#36](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/36),
  [\#5](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/5)).
- [`contours()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/contours.md)
  has a `labels` argument, to outline regions of a volume of labels. Its
  legend shows the label values
  ([\#35](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/35),
  [\#62](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/62),
  [\#11](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/11)).
- [`overlay()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/overlay.md)
  has an `interpolate` argument; use `FALSE` for sharp label edges
  ([\#34](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/34),
  [\#18](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/18)).
- [`addtitle()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/addtitle.md)
  has a `side` argument for the row layout
  ([\#37](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/37),
  [\#16](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/16)).
- [`legend()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/legend.md)
  has `global = TRUE`, for one legend beside all rows in the row layout
  ([\#39](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/39),
  [\#15](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/15)),
  and a `digits` argument
  ([\#63](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/63)).
- [`grobify()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/grobify.md)
  and
  [`draw()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md)
  have a `sliceBg` argument, to change or remove the black rectangle
  behind the slices.
  [`draw()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/draw.md)
  gives other arguments to
  [`grobify()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/grobify.md)
  ([\#64](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/64)).
- [`defaultCol()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/defaultCol.md)
  and
  [`defaultRCol()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/defaultRCol.md)
  are exported, and the options `MRIcrotomeCol` and `MRIcrotomeRcol`
  change them
  ([\#29](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/29),
  [\#17](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/17)).
- `%>%` is re-exported, so
  [`library(MRIcrotome)`](https://github.com/Mouse-Imaging-Centre/MRIcrotome)
  is enough for the examples
  ([\#65](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/65)).
- When `low` or `high` is not given, the colour range is the 2nd to 98th
  percentile of the volume
  ([\#33](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/33),
  [\#6](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/6)).

### Bug fixes

- More than one overlay in a slice series no longer stops with
  “subscript out of bounds”
  ([\#28](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/28),
  [\#22](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/22)).
- A slice indicator now works without a legend
  ([\#31](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/31),
  [\#3](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/3)).
- Legend labels stay on the page
  ([\#32](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/32),
  [\#8](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/8)).
- Pipe steps return a copy and do not change their input, so one partial
  figure can be the start of more than one figure
  ([\#49](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/49)).
- [`anatomy()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/anatomy.md)
  with no volume slices the earlier anatomy again for the new series, so
  it follows that series’ slices, rows, columns and dimension
  ([\#50](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/50)).
- Two
  [`contours()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/contours.md)
  (or
  [`anatomy()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/anatomy.md))
  layers in one series no longer replace each other. A layer name that
  is used or reserved gives an error
  ([\#51](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/51)).
- `alpha` works for each value from 0 to 1 and for each colour format
  ([\#52](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/52)).
- [`anatomySliceIndicator()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/anatomySliceIndicator.md)
  uses `lineColour`
  ([\#53](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/53)).
- Contours and slice indicator lines are on the voxels of the image.
  Before, they were half a voxel up and to the right. With
  `options(RMINC_flip_image = FALSE)`, they now flip with the image
  ([\#54](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/54)).
- The lower end of the overlay colour scale is inclusive
  ([\#27](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/27)).
- A second
  [`legend()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/legend.md)
  on one layer changes that legend; it does not add another one. If one
  [`legend()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/legend.md)
  of a series is global, the series’ legend panel is global
  ([\#73](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/73)).

### Error messages

- Clear errors for a file path or a `mincSingleDim` in place of a 3D
  array
  ([\#30](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/30),
  [\#14](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/14)),
  a `dimension`, `nrow` or `ncol` that is not valid
  ([\#55](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/55)),
  slices outside the volume
  ([\#57](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/57)),
  a series with no layers and
  [`legend()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/legend.md)
  with no layer
  ([\#58](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/58)),
  a volume with only `NA` values
  ([\#59](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/59)),
  and a `layout` that is not `"column"` or `"row"`
  ([\#61](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/61)).
- A slice series with `slices` and only one of `nrow` and `ncol`
  calculates the other
  ([\#56](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/56)).
- A slice indicator can come before the first layer
  ([\#58](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/58)).
- `low == high` draws one colour with a warning; before, the layer was
  transparent
  ([\#60](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/60)).

### Documentation

- The vignette builds from the package, with figures
  ([\#43](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/43),
  [\#68](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/68)).
  A pkgdown site builds the reference pages and vignette
  ([\#69](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/69)).
- The README documents the native pipe
  ([\#38](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/38)),
  the slice order and orientation
  ([\#40](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/40)),
  the device size
  ([\#41](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/41)),
  and that RMINC is needed only to read MINC files
  ([\#76](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/76)).
  The
  [`legend()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/legend.md)
  help says that it masks
  [`graphics::legend()`](https://rdrr.io/r/graphics/legend.html)
  ([\#74](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/74)).

### Package and checks

- `R CMD check --as-cran` passes with only the “New submission” note
  ([\#44](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/44)).
  The package has a `LICENSE` file
  ([\#42](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/42)).
- `DESCRIPTION` asks for R 2.10 or later, which the compressed example
  data needs. The package code needs nothing newer, but the current
  versions of purrr and testthat need R 4.1, so CI checks R 4.1 as the
  oldest version
  ([\#77](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/77)).
- CI checks on Linux, macOS and Windows, and on R-devel, the current
  release, the previous release and R 4.1
  ([\#25](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/25),
  [\#47](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/47),
  [\#75](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/75)).
  The tests include visual snapshots
  ([\#48](https://github.com/Mouse-Imaging-Centre/MRIcrotome/issues/48)).
