# Cumulative counts per patient, site and study

Cumulative counts per patient, site and study

## Usage

``` r
cumcount_data(obs, pred = NULL)
```

## Arguments

- obs:

  Observed values: `site_id`, `patient_id`, `visit`, `value`.

- pred:

  Optional predictions in the same format, e.g. for selected sites only.

## Value

A list with `patients` (cumulative observed counts per visit index),
`study` (mean per visit index) and `site_mean` (observed and, where
available, predicted mean per site and visit index). Means at visit
index `k` use the patients with at least `k` visits.
