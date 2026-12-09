# Apply a fitted data preparation

Orders visits by participant and time, transforms and standardizes the
attributes, fills missing values with 0 (the training mean) and builds
sequences padded at the end.

## Usage

``` r
prep_apply(prep, data)
```

## Arguments

- prep:

  A `qtldeep_prep` object from
  [`prep_fit()`](https://impala-consortium.github.io/qtldeep/reference/prep_fit.md).

- data:

  Data frame with the identifier, time and attribute columns.

## Value

A list with

- `data`: `data` ordered by participant and time;

- `rows`: standardized values, one row per visit of `data`;

- `rows_mask`: 1 where a value of `rows` was observed;

- `rows_time`: days since the first visit per row, divided by the
  training time scale;

- `ids`: site and participant per sequence;

- `x`: values, an N x T x p array padded with 0, with T at least the
  longest training sequence;

- `mask`: N x T x p array, 1 where a value was observed;

- `time`: N x T x 2 array of days since the first and since the previous
  visit, divided by the training time scale;

- `lengths`: visits per sequence.
