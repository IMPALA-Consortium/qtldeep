# Attribute table with study-normalized contributions

Attribute table with study-normalized contributions

## Usage

``` r
attribute_table(object, sub, scores = NULL)
```

## Arguments

- object:

  An `hsps_funnel` or `hsps_ecdf` object.

- sub:

  Visit-level deviation scores of the site or patient.

- scores:

  Attribute funnel scores of the site or patient, or `NULL`.

## Value

A data frame with `attribute`, `direction`, `ratio` (mean contribution
relative to the study mean), `share` (% of summed ratios) and, with
`scores`, `level` (only with nominal attributes), `metric`, `z` and
`flag`, for nominal attributes of the level with the largest absolute
z-score; ordered by absolute z-score, or by share without `scores`.
