# Reconstruction loss on observed values

Squared errors are averaged over the observed cells of each attribute,
then over the attributes with at least one observed cell, so missing
values and padding contribute nothing and an often missing attribute
keeps its weight. See ADR-0012.

## Usage

``` r
masked_mse(yhat, y, mask)
```

## Arguments

- yhat, y:

  Predicted and observed tensors, (N, p) or (N, T, p).

- mask:

  Tensor of the same shape, 1 where `y` was observed.

## Value

A scalar loss tensor.
