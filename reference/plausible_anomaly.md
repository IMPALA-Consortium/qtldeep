# Make an attribute wrong but plausible at anomalous sites

Make an attribute wrong but plausible at anomalous sites

## Usage

``` r
plausible_anomaly(data, column, sites, anomaly)
```

## Arguments

- data:

  Simulated data, ordered by participant and visit.

- column:

  Attribute to alter.

- sites:

  Anomalous sites.

- anomaly:

  `"swap"`, `"permute"`, `"resample"` or `"repeat_first"`, see
  [`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md).

## Value

The altered values of `column`.
