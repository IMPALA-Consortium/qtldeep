# Tune the upper-tail probability by cross-validation

Tune the upper-tail probability by cross-validation

## Usage

``` r
tune_q(scores, labels, metric, folds, q_grid)
```

## Arguments

- scores:

  Site scores.

- labels:

  True site labels.

- metric:

  Criterion to maximize.

- folds:

  Number of folds.

- q_grid:

  Candidate `q` values.

## Value

A list with `q_star` and the CV `curve`.
