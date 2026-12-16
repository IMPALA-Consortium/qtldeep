# Reconstruction loss per participant

Averages the loss terms of each participant over its observed cells per
attribute, then over the attributes it has observed, as
[`masked_loss()`](https://impala-consortium.github.io/qtldeep/reference/masked_loss.md)
does for all participants together.

## Usage

``` r
participant_loss(
  yhat,
  y,
  mask,
  loss_map,
  huber_delta = 1,
  column_attribute = seq_along(loss_map),
  participant = NULL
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

- participant:

  Participant of every row of a (rows, columns) tensor; `NULL` for
  (participants, visits, columns) tensors.

## Value

A numeric vector with one loss per participant.
