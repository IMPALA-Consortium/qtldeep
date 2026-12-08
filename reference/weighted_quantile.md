# Weighted ECDF inverse

`inf{x : F_w(x) >= q}` in the sense of Eq. (7); rolling recalibration
uses the weights to down-weight historical windows.

## Usage

``` r
weighted_quantile(x, w, q)
```

## Arguments

- x:

  Numeric values.

- w:

  Non-negative weights, same length as `x`.

- q:

  Probability in (0, 1).

## Value

A single value of `x`.
