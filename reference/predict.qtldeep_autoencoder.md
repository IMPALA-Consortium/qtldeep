# Predictions of a fitted autoencoder

`newdata` is normalized with the stored centre and scale, reconstructed
by every run's model, averaged and returned on the data scale.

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

  Long-format data frame with the identifier and attribute columns used
  in
  [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- ...:

  Unused.

## Value

A data frame with the identifier columns and one prediction column per
attribute, ordered by subject and visit.
