# Masked reconstruction loss for one group of attributes

Elementwise losses are multiplied by the (N, T, 1) padding mask and
normalized by the number of real time points, so padded steps contribute
no gradient whatever the mix of sequence lengths in a batch.

## Usage

``` r
masked_group_loss(yhat, y, mask, type, nb_theta)
```

## Arguments

- yhat, y:

  Predicted and observed (N, T, p) tensors.

- mask:

  Padding mask tensor (N, T, 1).

- type:

  Loss type.

- nb_theta:

  Negative-binomial size parameter.

## Value

A scalar loss tensor.
