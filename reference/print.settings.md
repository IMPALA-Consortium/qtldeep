# Settings objects

Settings of a model
([`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md),
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
or a scoring method
([`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
[`quantile_threshold()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)).
They are passed to
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
or
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md),
and kept in the results as `model` and `method`. Settings derived from
the data are marked `(derived)`.

## Usage

``` r
# S3 method for class 'settings'
print(x, ...)
```

## Arguments

- x:

  A settings object.

- ...:

  Unused.

## Value

`x`, invisibly.
