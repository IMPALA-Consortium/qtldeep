# Cumulative counts per site and patient

Recreates the `{simaerep}` study plot for any attribute scored by
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).
Counts per visit are accumulated per participant; cumulative counts are
plotted as given. The left panel shows the mean cumulative count per
site over each patient's visit index (1, 2, ...) against the study mean
(gold); flagged sites are coloured. The right panel has one facet per
selected site with each patient's cumulative count coloured by the
patient flag, the site's observed mean (solid) and, when `predictions`
are given, its expected mean (dashed), and the study mean. The site
signal is the gap between the solid and dashed lines; the dashed line is
close to the study mean when the site's patients resemble the study
population. Means at visit `k` use the patients with at least `k`
visits. Intended for count attributes such as adverse events.

## Usage

``` r
plot_cumcounts(
  x,
  attribute,
  site_id = NULL,
  n_sites = 16L,
  accumulate = NULL,
  data = NULL,
  predictions = NULL,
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

  Attribute to accumulate.

- site_id:

  Optional site identifier(s) for the right panel.

- n_sites:

  Maximum number of sites in the right panel.

- accumulate:

  Sum the values per participant; by default for attributes of type
  `"count"`.

- data:

  Data used for scoring; looked up by name in `env` when `NULL`.

- predictions:

  Optional predictions with the identifier and attribute columns used in
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
  on the data scale.

- env:

  Environment to look up `data` in.

## Value

A `patchwork` object if patchwork is installed, otherwise a list of two
`ggplot` objects, `study` and `sites`.

## Details

Sites are selected in this order: `site_id` if given, otherwise the
sites flagged for `attribute`, otherwise the `n_sites` sites with the
largest absolute z-score.
