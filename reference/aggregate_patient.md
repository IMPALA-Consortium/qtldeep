# Patient-level aggregation of visit deviation scores (Equation 4)

Aggregates visit-level deviation scores within each patient using the
operator `g1`. The arithmetic mean weights all visits equally; the sum
measures total deviation burden; the maximum reacts to a single extreme
deviation; the median is robust to occasional large scores.

## Usage

``` r
aggregate_patient(
  visit_deviation_scores,
  g1 = c("mean", "median", "sum", "max"),
  id_col = "patient_id",
  score_col = "score"
)
```

## Arguments

- visit_deviation_scores:

  A data frame with one row per visit containing at least a patient
  identifier column and a score column.

- g1:

  Aggregation operator: `"mean"`, `"median"`, `"sum"` or `"max"`.

- id_col:

  Name of the patient identifier column.

- score_col:

  Name of the visit-level deviation score column.

## Value

A data frame with one row per patient: `patient_id`, `E_patient` and
`n_visits`. Visits with a missing score are left out, and patients
without any scored visit are not listed.
