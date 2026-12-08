# Funnel plots of site and patient scores

Internal implementations of the funnel types of
[`plot.hsps_funnel()`](https://impala-consortium.github.io/qtldeep/reference/plot.hsps_funnel.md).

## Usage

``` r
plot_site_funnel(x, log_x = "auto", label_flagged = TRUE)

plot_patient_funnel(x, site_id = NULL, log_x = "auto", label_flagged = TRUE)

plot_site_attribute_funnel(
  x,
  attributes = NULL,
  log_x = "auto",
  label_flagged = TRUE
)

plot_patient_attribute_funnel(
  x,
  attributes = NULL,
  site_id = NULL,
  log_x = "auto",
  label_flagged = TRUE
)
```

## Arguments

- x:

  An `hsps_funnel` object.

- log_x:

  Use a log10 exposure axis: `TRUE`, `FALSE` or `"auto"`.

- label_flagged:

  Label flagged sites or patients with their identifier.

- site_id:

  Optional site identifier(s); these sites' patients are highlighted and
  all other patients are drawn in grey.

- attributes:

  Optional subset of attributes to plot.

## Value

A `ggplot` object.
