# Example volumes for the examples and the vignette

Returns three volumes in the same 50 x 50 x 50 voxel space, so that the
examples and the vignette run without MINC files or RMINC.

## Usage

``` r
exampleVolumes()
```

## Value

A list with the 3D arrays `anatomy`, `stats` and `labels`.

## Details

`anatomy` is real data: a cut-out of a mouse brain MRI with 0.056 mm
voxels (the region looks like the cerebellum). It is `brain_cut_out.mnc`
from the RMINC test data
(<https://github.com/Mouse-Imaging-Centre/RMINC-test-data>), which has
the same copyright holder and licence (BSD-3-Clause) as this package.
Its values go from about 190 to 2420. Dark tissue is about 600 to 1030
and light tissue is above that.

`stats` is made up: a smooth map that looks like t-statistics, with one
positive and one negative peak (about +6 and -5) on a low background.

`labels` divides `anatomy` by intensity only: 0 outside the tissue, 1
for dark tissue and 2 for light tissue. In this image, these are mostly
white matter and grey matter, but they are not a segmentation.

The volumes are the same each time; the function does not use the random
number generator.

## Examples

``` r
v <- exampleVolumes()
str(v)
#> List of 3
#>  $ anatomy: num [1:50, 1:50, 1:50] 724 735 717 699 694 708 691 686 714 737 ...
#>  $ stats  : num [1:50, 1:50, 1:50] 0.0504 0.0952 0.1296 0.1497 0.1533 ...
#>  $ labels : int [1:50, 1:50, 1:50] 1 1 1 1 1 1 1 1 1 1 ...
sliceSeries(nrow = 2, ncol = 3, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()
```
