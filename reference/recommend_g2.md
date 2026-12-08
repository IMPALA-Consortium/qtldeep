# Recommended site-level aggregation operator

Implements the paper's guideline for choosing `g2`: `"mean"` for sites
with at least 10 patients, `"trimmed"` for 5 to 9 patients, and
`"median"` for sites with fewer than 5 patients.

## Usage

``` r
recommend_g2(n_patients)
```

## Arguments

- n_patients:

  Integer vector of enrollment counts.

## Value

Character vector of recommended operators, one per element.
