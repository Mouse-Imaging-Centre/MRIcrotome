# Compute bounding box of a mask volume

Given a binary mask, returns the begin and end slices along the
specified dimension, with optional padding. Useful for setting the
`begin` and `end` arguments of
[`sliceSeries`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/sliceSeries.md).

## Usage

``` r
maskBounds(mask, dimension, padding = 10)
```

## Arguments

- mask:

  A 3D array where non-zero values indicate the region of interest.

- dimension:

  The dimension (1, 2, or 3) along which to compute bounds.

- padding:

  Number of voxels to add as padding on each side. Defaults to 10.

## Value

A named numeric vector with elements `begin` and `end`.

## Examples

``` r
v <- exampleVolumes()
darkTissue <- v$labels == 1
bounds <- maskBounds(darkTissue, dimension = 2, padding = 2)
bounds
#> begin   end 
#>     1    50 
sliceSeries(nrow = 1, ncol = 4, begin = bounds["begin"], end = bounds["end"]) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  draw()
```
