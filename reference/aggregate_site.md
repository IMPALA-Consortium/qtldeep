# Site-level aggregation of patient deviation scores (Equation 5)

Aggregates patient-level deviation scores within each site using the
operator `g2`. The arithmetic mean is efficient for larger sites (10 or
more patients), the trimmed mean balances robustness and efficiency for
intermediate enrollment (5 to 9 patients at `trim = 0.10`), and the
median offers maximum robustness for very small sites.

## Usage

``` r
aggregate_site(
  patient_scores,
  g2 = c("mean", "trimmed", "median"),
  trim = 0.1,
  id_col = "site_id",
  score_col = "E_patient"
)
```

## Arguments

- patient_scores:

  A data frame with one row per patient containing at least a site
  identifier column and a score column.

- g2:

  Aggregation operator: `"mean"`, `"trimmed"` or `"median"`.

- trim:

  Fraction to trim from each tail when `g2 = "trimmed"`.

- id_col:

  Name of the site identifier column.

- score_col:

  Name of the patient-level score column.

## Value

A data frame with one row per site: `site_id`, `E_site` and
`n_patients`.
