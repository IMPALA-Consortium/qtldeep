# Constructors and validators for qtldeep and hsps S3 classes

Following the Advanced R pattern, `new_*()` constructors only set the
class and `validate_*()` functions check the structure. User-facing
helpers call both:
[`prep_fit()`](https://impala-consortium.github.io/qtldeep/reference/prep_fit.md),
[`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md),
[`lstm_ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/lstm_ae_fit.md),
[`calibrate_threshold()`](https://impala-consortium.github.io/qtldeep/reference/calibrate_threshold.md),
[`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md),
[`flag_sites()`](https://impala-consortium.github.io/qtldeep/reference/flag_sites.md),
[`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md),
[`deviation_scores_visit()`](https://impala-consortium.github.io/qtldeep/reference/deviation_scores_visit.md),
[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md),
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
and
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

## Usage

``` r
new_qtldeep_autoencoder(x)

validate_qtldeep_autoencoder(x)

new_hsps(x, class = character())

validate_hsps(x)

validate_hsps_ecdf(x)

validate_hsps_funnel(x)

new_hsps_inspection(x, class = character())

validate_hsps_inspection(x)

new_qtldeep_sim(x)

validate_qtldeep_sim(x)

new_qtldeep_ae(x)

validate_qtldeep_ae(x)

new_hsps_threshold(x)

validate_hsps_threshold(x)

new_hsps_flags(x)

validate_hsps_flags(x)

new_qtldeep_cross_fit(x)

validate_qtldeep_cross_fit(x)

new_hsps_dataref(name = NULL, fingerprint = list())

validate_hsps_dataref(x)

new_hsps_visit_deviation_scores(x)

validate_hsps_visit_deviation_scores(x)

new_qtldeep_lstm_ae(x)

validate_qtldeep_lstm_ae(x)

new_qtldeep_prep(x)

validate_qtldeep_prep(x)
```

## Arguments

- x:

  A list with the class fields (a data frame for flags).

- class:

  Subclasses to prepend.

- name:

  Name of the referenced object, or `NULL` when it was passed as an
  expression.

- fingerprint:

  List with `nrow`, `columns` and `sums`.

## Value

`x` with its class set (constructors) or `x` unchanged after checking
(validators).
