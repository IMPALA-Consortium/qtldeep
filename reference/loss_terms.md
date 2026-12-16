# Loss of every observed cell

Elementwise losses as described in
[`masked_loss()`](https://impala-consortium.github.io/qtldeep/reference/masked_loss.md).
A nominal attribute gets its cross-entropy in its first level column and
no loss in the others, so every attribute has exactly one term column.

## Usage

``` r
loss_terms(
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

A list with tensors `value` and `observed` of the shape of `y`;
`observed` is 1 for the observed cells of term columns.
