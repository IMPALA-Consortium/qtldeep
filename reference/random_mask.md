# Random masks for training

With `"attribute"`, each attribute of a unit is masked with probability
`mask_rate`, at all visits of a sequence, and at least one attribute of
every unit stays unmasked. With `"value"`, each value is masked with
probability `mask_rate`.

## Usage

``` r
random_mask(masking, mask_rate, n_units, n_attributes, n_visits = NULL)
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

A logical matrix (units, attributes) or array (units, visits,
attributes), `TRUE` where masked.
