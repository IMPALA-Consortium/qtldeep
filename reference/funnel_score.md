# Funnel-plot z-scores for group means

Standardizes group (e.g. site) means of a unit-level value (visit- or
patient-level) against the pooled mean, accounting for group size the
way a funnel plot does: the standard error of a group mean shrinks with
`sqrt(n)`, so small groups need a larger deviation to be flagged. The
raw z-scores are then corrected for overdispersion with
`phi = mean(z0^2)`, following the funnel-plot convention used in `{gsm}`
and `{simaerep}`.

## Usage

``` r
funnel_score(value, group)
```

## Arguments

- value:

  Numeric vector of unit-level values. Non-finite values are dropped.

- group:

  Vector of group identifiers, same length as `value`.

## Value

A data frame with one row per group: `group`, `exposure` (number of
units), `metric` (group mean), `z0` (unadjusted z-score) and `z`
(overdispersion-adjusted z-score). The pooled mean `mu`, pooled standard
deviation `sigma` and overdispersion `phi` are attached as attribute
`"params"`.
