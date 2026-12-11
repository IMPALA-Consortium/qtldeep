# Faceted attribute funnel plot

Faceted attribute funnel plot

## Usage

``` r
attribute_funnel_plot(
  x,
  df,
  params,
  log_x,
  label_flagged,
  label = "site_id",
  background = NULL,
  lim = NULL
)
```

## Arguments

- x:

  An `hsps` object.

- df:

  Attribute scores with `panel`, `direction` and `exposure`.

- params:

  Funnel parameters per panel.

- log_x:

  Use a log10 exposure axis.

- label_flagged:

  Label flagged points.

- label:

  Column used for labels.

- background:

  Optional points drawn in grey behind `df`.

- lim:

  Optional precomputed limits.

## Value

A `ggplot` object.
