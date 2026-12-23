# Fixed masks for prediction

Every value is masked in exactly one pass. With `"attribute"`, pass `a`
masks attribute `a` at all visits. With `"value"`, there are
`ceiling(1 / mask_rate)` passes and the value at visit `v` of attribute
`a` is masked in pass `((v - 1) + (a - 1)) %% K + 1`.

## Usage

``` r
prediction_masks(masking, mask_rate, n_units, n_attributes, n_visits = NULL)
```

## Arguments

- masking:

  `"attribute"` or `"value"`.

- mask_rate:

  Share of masked units.

- n_units:

  Number of units: visits for feed-forward models, participants for
  sequence models.

- n_attributes:

  Number of attributes.

- n_visits:

  Visits per sequence; `NULL` for feed-forward models.

## Value

A list of logical matrices or arrays as from
[`random_mask()`](https://impala-consortium.github.io/qtldeep/reference/random_mask.md),
one per pass.
