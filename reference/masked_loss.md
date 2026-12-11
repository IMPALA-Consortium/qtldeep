# Reconstruction loss on observed values

The elementwise loss of a numeric attribute is the squared error or the
Huber loss scaled to equal the squared error below `huber_delta`: `e^2`
if `|e| <= delta`, else `2 * delta * |e| - delta^2`, or the Poisson loss
`exp(yhat) - y * yhat` of a log expected count. Binary attributes use
the binary cross-entropy of their logit, nominal attributes the
cross-entropy of the softmax over their level columns. Losses are
averaged over the observed cells of each attribute, then over the
attributes with at least one observed cell, so missing values and
padding contribute nothing, an often missing attribute keeps its weight
and a nominal attribute counts once.

## Usage

``` r
masked_loss(
  yhat,
  y,
  mask,
  loss_map,
  huber_delta = 1,
  column_attribute = seq_along(loss_map)
)
```

## Arguments

- yhat, y:

  Predicted and observed tensors, (N, columns) or (N, T, columns).

- mask:

  Tensor of the same shape, 1 where `y` was observed.

- loss_map:

  Loss of every attribute, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md).

- huber_delta:

  Huber threshold on the standardized scale.

- column_attribute:

  Position in `loss_map` of the attribute of every column; by default
  one column per attribute.

## Value

A scalar loss tensor.
