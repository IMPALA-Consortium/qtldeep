# Categorical levels over visits as an alluvial plot

Shows how patients move between the levels of a binary, nominal or
ordinal attribute from visit to visit. Each selected site gets its own
facet, labelled with its z-score and number of patients; all other sites
are pooled into a last facet for comparison. Missing values are shown as
the level `"missing"`. The z-score of a nominal attribute is the one of
its most extreme level.

## Usage

``` r
plot_alluvial(
  x,
  attribute,
  site_id = NULL,
  n_sites = 6L,
  data = NULL,
  env = parent.frame()
)
```

## Arguments

- x:

  An `hsps_funnel` object from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- attribute:

  Binary, nominal or ordinal attribute.

- site_id:

  Optional site identifier(s), one facet per site.

- n_sites:

  Maximum number of selected sites.

- data:

  Data used for scoring; looked up by name in `env` when `NULL`.

- env:

  Environment to look up `data` in.

## Value

A `ggplot` object.

## Details

Sites are selected in this order: `site_id` if given, otherwise the
sites flagged for `attribute`, otherwise the `n_sites` sites with the
largest absolute z-score. Needs ggalluvial.
