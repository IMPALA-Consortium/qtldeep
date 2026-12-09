# Reconstruction loss on observed values

The elementwise loss of an attribute is the squared error or the Huber
loss scaled to equal the squared error below `huber_delta`: `e^2` if
`|e| <= delta`, else `2 * delta * |e| - delta^2`. Losses are averaged
over the observed cells of each attribute, then over the attributes with
at least one observed cell, so missing values and padding contribute
nothing and an often missing attribute keeps its weight.

## Usage

``` r
masked_loss(yhat, y, mask, loss_map, huber_delta = 1)
```

## Arguments

- yhat, y:

  Predicted and observed tensors, (N, p) or (N, T, p).

- mask:

  Tensor of the same shape, 1 where `y` was observed.

- loss_map:

  Loss of every attribute, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md).

- huber_delta:

  Huber threshold on the standardized scale.

## Value

A scalar loss tensor.
