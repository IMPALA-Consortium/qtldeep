# Flag anomalous sites (Equation 8)

Compares each site-level deviation score against the calibrated
threshold and flags sites whose score exceeds it.

## Usage

``` r
flag_sites(site_scores, alpha)
```

## Arguments

- site_scores:

  Data frame with columns `site_id` and `E_site` as returned by
  [`aggregate_site()`](https://impala-consortium.github.io/qtldeep/reference/aggregate_site.md).

- alpha:

  Numeric threshold, or a `hsps_threshold` object returned by
  [`calibrate_threshold()`](https://impala-consortium.github.io/qtldeep/reference/calibrate_threshold.md).

## Value

A data frame of class `hsps_flags` with columns `site_id`, `score`,
`threshold` and `flagged`.
