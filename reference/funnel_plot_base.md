# Funnel plot layers

Funnel plot layers

## Usage

``` r
funnel_plot_base(
  df,
  lim,
  mu,
  log_x,
  label_flagged,
  label = "site_id",
  background = NULL
)
```

## Arguments

- df:

  Points with `exposure`, `metric` and `flag`.

- lim:

  Control limits from
  [`funnel_limits()`](https://impala-consortium.github.io/qtldeep/reference/funnel_limits.md).

- mu:

  Data frame with the centre line `mu`.

- log_x:

  Use a log10 exposure axis.

- label_flagged:

  Label flagged points.

- label:

  Column used for labels.

- background:

  Optional points drawn in grey behind `df`.

## Value

A `ggplot` object.
