# Inspect a site or patient of the empirical quantile scoring

For a site: its ECDF score against the threshold, its patients ranked by
their `g1` score, and its attributes. For a patient: its `g1` score, its
visits ranked by deviation score, and its attributes. Attributes are
ranked by `share`, the mean contribution relative to the study mean, as
a percentage of all attributes; ECDF scoring has no per-attribute
z-scores.

## Usage

``` r
# S3 method for class 'hsps_ecdf'
inspect(x, site_id = NULL, patient_id = NULL, ...)

# S3 method for class 'hsps_ecdf_inspection'
print(x, top_patients = 5L, top_visits = 5L, top_attributes = 10L, ...)

# S3 method for class 'hsps_ecdf_inspection'
plot(x, top_attributes = 10L, ...)
```

## Arguments

- x:

  An `hsps_ecdf` object.

- site_id:

  Site to inspect.

- patient_id:

  Patient to inspect; give either `site_id` or `patient_id`.

- ...:

  Unused.

- top_patients, top_visits, top_attributes:

  Number of rows to show.

## Value

An object of class `c("hsps_ecdf_inspection", "hsps_inspection")` with
`level`, `id`, `summary`, `attributes` and either `patients` or
`visits`.
