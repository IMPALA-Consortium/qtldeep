# Funnel scores per site

Funnel scores per site

## Usage

``` r
funnel_by_unit(value, visit_df, exposure)
```

## Arguments

- value:

  Visit-level values.

- visit_df:

  Visit-level data with `site_id` and `patient_id`.

- exposure:

  `"visits"` (visits are units) or `"patients"` (patient means are
  units).

## Value

Output of
[`funnel_score()`](https://impala-consortium.github.io/qtldeep/reference/funnel_score.md)
with `group` renamed to `site_id`.
