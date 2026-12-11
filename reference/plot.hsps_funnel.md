# Plot funnel scores

One entry point for all plots of an `hsps_funnel` object. Returns the
`ggplot` (a patchwork object for `"cumcounts"`), so it can be extended
with `+`.

## Usage

``` r
# S3 method for class 'hsps_funnel'
plot(
  x,
  what = c("site_funnel", "patient_funnel", "site_attribute_funnel",
    "patient_attribute_funnel", "spaghetti", "cumcounts", "alluvial"),
  data = NULL,
  predictions = NULL,
  env = parent.frame(),
  ...
)
```

## Arguments

- x:

  An `hsps_funnel` object from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- what:

  Plot type, see Details.

- data:

  Data used for scoring; looked up by name in `env` when `NULL`.

- predictions:

  Optional predictions with the identifier and attribute columns used in
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
  on the data scale.

- env:

  Environment to look up `data` in.

- ...:

  Options of the selected plot: `log_x` (`"auto"`, `TRUE` or `FALSE`;
  `"auto"` uses log10 when exposure spans at least one order of
  magnitude), `label_flagged`, `site_id`, `attributes` for the funnels;
  `values_from`, `flags_from`, `site_id`, `colour_by`, `show_predicted`
  for `"spaghetti"`; `attribute`, `site_id`, `n_sites`, `accumulate` for
  `"cumcounts"`; `attribute`, `site_id`, `n_sites` for `"alluvial"`.

## Value

A `ggplot` object, or a patchwork object for `"cumcounts"`.

## Details

- `"site_funnel"`, `"patient_funnel"`: mean (transformed) visit
  deviation score per site or patient against its exposure, with
  two-sided control limits. Limits widen for small exposure, so a small
  site or a patient with few visits needs a larger deviation to be
  flagged.

- `"site_attribute_funnel"`, `"patient_attribute_funnel"`: signed mean
  residual per site or patient and attribute, with limits on the side(s)
  given by the attribute's risk direction; nominal attributes get one
  panel per level.

- `"spaghetti"`: patient trajectories of a data column, see the
  `values_from`, `flags_from` and `show_predicted` options.

- `"cumcounts"`: cumulative counts per site and patient, as in
  `{simaerep}`, with the expected count from `predictions`. Attributes
  of type `"count"` are accumulated per participant, others plotted as
  given; set `accumulate` to change this.

- `"alluvial"`: levels of a binary, nominal or ordinal attribute over
  visits, one facet per selected site and one for all other sites. Needs
  ggalluvial.

Plots of raw values (`"spaghetti"`, `"cumcounts"`) read the data used
for scoring through its
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)
and need a numeric, ordinal or binary attribute; `"alluvial"` reads it
the same way. Predictions are not stored; pass them as `predictions` to
draw expected values, e.g. `predict(m, data)` for an
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).
