# Predictions of a fitted autoencoder

`newdata` is prepared with the stored data preparation, reconstructed by
every run's model, averaged and returned on the data scale.

## Usage

``` r
# S3 method for class 'qtldeep_autoencoder'
predict(object, newdata, ...)
```

## Arguments

- object:

  A `qtldeep_autoencoder` object from
  [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- newdata:

  Data frame with the identifier, time and attribute columns used in
  [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- ...:

  Unused.

## Value

A data frame with the identifier and time columns and one prediction
column per attribute, ordered by participant and time, with predictions
also for missing values.
