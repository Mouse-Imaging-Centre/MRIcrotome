# Add anatomy slices

Adds the anatomy slices, or anything that can serve as an underlay.

## Usage

``` r
anatomy(
  ssm,
  volume = NULL,
  low = NULL,
  high = NULL,
  col = gray.colors(255, start = 0),
  alpha = NULL,
  name = "anatomy"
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

  Inclusive lower end of colour scale. If NULL, the 2nd percentile of
  the volume is used. Ignored if volume is a matrix of hexadecimals.

- high:

  Inclusive upper end of colour scale. If NULL, the 98th percentile of
  the volume is used. Ignored if volume is a matrix of hexadecimals.

- col:

  The colour scale. Defaults to gray.

- alpha:

  Value between 0 and 1, 0 being full transparent and 1 fully opaque.

- name:

  An optional name. It must be different from the names of the other
  layers and reserved fields of the slice series. With no name, the
  first anatomy layer of a series is named `"anatomy"` and each later
  one gets a unique name.

## Value

The slices series for continuation down the pipe.

## Details

If `volume` is NULL, the most recent earlier `anatomy()` call with a
volume is repeated for the current slice series, with that call's
volume, `low`, `high`, `col` and `alpha`. The slices, rows, columns and
dimension come from the current series. Give `low`, `high`, `col` or
`alpha` to change only that value.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  draw()


# reuse the anatomy in a second series along another dimension
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  sliceSeries(dimension = 1) %>%
  anatomy() %>%
  draw()
```
