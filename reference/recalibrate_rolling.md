# Rolling-window threshold recalibration

Recalculates the alert threshold from the most recent adjudicated-clean
site scores while progressively down-weighting historical scores,
keeping calibration aligned with the study's evolving characteristics.

## Usage

``` r
recalibrate_rolling(history, new, q, prior_weight = 0.5)
```

## Arguments

- history:

  Numeric vector of historical (prior-window) site scores.

- new:

  Numeric vector of new adjudicated-clean site scores.

- q:

  Target upper-tail probability.

- prior_weight:

  Weight applied to each historical observation relative to 1 for each
  new observation; values below 1 down-weight history.

## Value

An object of class `hsps_threshold` with the recalibrated `alpha`.
