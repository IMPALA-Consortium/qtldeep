# Encode covariates with a fitted data preparation

Levels not seen in training give one warning listing them; their
indicators are 0 and a binary covariate gets its training share.

## Usage

``` r
covariate_values(prep, data)
```

## Arguments

- prep:

  A `qtldeep_prep` object.

- data:

  Data frame with the covariate columns.

## Value

A matrix with one row per row of `data` and one column per encoded
covariate column.
