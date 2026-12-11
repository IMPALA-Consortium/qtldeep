# Counts per patient, site and study

Counts per patient, site and study

## Usage

``` r
cumcount_data(obs, pred = NULL, accumulate = FALSE)
```

## Arguments

- obs:

  Observed counts: `site_id`, `patient_id`, `visit`, `value`.

- pred:

  Optional predictions in the same format, e.g. for selected sites only.

- accumulate:

  Sum the values per participant; otherwise they are cumulative counts
  already.

## Value

A list with `patients` (observed cumulative counts per visit index),
`study` (mean per visit index) and `site_mean` (observed and, where
available, predicted mean per site and visit index). Means at visit
index `k` use the patients with at least `k` visits.
