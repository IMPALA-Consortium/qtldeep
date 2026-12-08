# Precision, recall and F1

Degenerate cells (e.g. no predicted positives in a CV fold) score 0
rather than `NA`, so one bad fold cannot sink the q\* tuning curve.

## Usage

``` r
classification_metrics(pred, truth)
```

## Arguments

- pred, truth:

  0/1 or logical predictions and true labels.

## Value

Named numeric vector: `precision`, `recall`, `f1`.
