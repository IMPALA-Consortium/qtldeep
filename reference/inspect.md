# Inspect a site or patient (Section 2.1.5)

Traces an alert back to where it comes from. For a site: its patients,
ranked by patient funnel z-score, and its attributes. For a patient: its
visits, ranked by visit deviation score, and its attributes. Attributes
are ranked by the absolute signed funnel z-score, so under- and
over-reporting can be told apart.

## Usage

``` r
# S3 method for class 'hsps_funnel'
inspect(x, site_id = NULL, patient_id = NULL, ...)

inspect(x, ...)
```

## Arguments

- x:

  A scoring result from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- site_id:

  Site to inspect.

- patient_id:

  Patient to inspect; give either `site_id` or `patient_id`.

- ...:

  Passed to methods.

## Value

For funnel scores, an object of class
`c("hsps_funnel_inspection", "hsps_inspection")`: a list with `level`
(`"site"` or `"patient"`), `id`, `summary`, `attributes` and either
`patients` (site level) or `visits` (patient level, with the attribute
of largest study-normalized contribution per visit). For ECDF scores,
see
[`inspect.hsps_ecdf()`](https://impala-consortium.github.io/qtldeep/reference/inspect.hsps_ecdf.md).

## Details

Each attribute's mean contribution to the deviation score is divided by
its study-wide mean (`ratio`), so an attribute the model fits poorly
everywhere is not mistaken for a local deviation; `share` gives each
ratio as a percentage of their sum. The `summary` row (deviation-score
z-score and flag) shows whether there is an outlier to explain at all.

The result keeps all patients, visits and attributes;
[`print()`](https://rdrr.io/r/base/print.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) show the top
rows. It is computed from the residuals stored in `x`, so neither data
nor predictions are needed. `inspect()` may be masked by
`arules::inspect()`; use `qtldeep::inspect()` then.
