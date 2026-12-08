# Visits ranked by deviation score

Visits ranked by deviation score

## Usage

``` r
visit_table(object, sub)
```

## Arguments

- object:

  An `hsps_funnel` or `hsps_ecdf` object.

- sub:

  Visit-level deviation scores of one patient.

## Value

A data frame with `visit`, `score` and `top_attribute`, the attribute
with the largest study-normalized contribution.
