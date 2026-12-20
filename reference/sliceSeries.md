# Initialize a slice series

Starts a new slices series, sets dimensions, slices to use, and rows and
columns.

## Usage

``` r
sliceSeries(
  ssm = NULL,
  slices = NULL,
  nrow = NULL,
  ncol = NULL,
  dimension = NULL,
  begin = NULL,
  end = NULL
)
```

## Arguments

- ssm:

  Provided as part of an ongoing pipe, not usually specified by user

- slices:

  A vector of integers representing which slices to use. Can be NULL, in
  which case nrow and ncol together with begin and end are used. If you
  give `slices` and only one of `nrow` or `ncol`, the other is
  calculated from the number of slices. If you give neither, the slices
  go in one row (or in the rows of the previous series).

- nrow:

  Rows in the slice series. If NULL and `slices` is given, calculated
  from the number of slices (or 1 if `ncol` is also NULL). Otherwise set
  to 1 if NULL and `ncol` is specified.

- ncol:

  Columns in the slice series. If NULL and `slices` is given, calculated
  from the number of slices. Otherwise set to 1 if NULL and `nrow` is
  specified.

- dimension:

  Dimension as integer (1, 2, or 3) for slice series.

- begin:

  First slice. Can be NULL if slices explicitly specified.

- end:

  Last slice. Can be NULL if slices explicitly specified.

## Value

Returns the slices series info for passing along the pipe.

## Examples

``` r
v <- exampleVolumes()
sliceSeries(nrow = 1, ncol = 4, begin = 10, end = 40) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  overlay(v$stats, low = 2, high = 6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()


# explicit slices; ncol is calculated from their number
sliceSeries(nrow = 1, slices = c(15, 25, 35)) %>%
  anatomy(v$anatomy, low = 600, high = 1400) %>%
  draw()
```
