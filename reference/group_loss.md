# Reconstruction loss for one group of attributes

The decoder emits unconstrained outputs: raw values for mse, logits for
bce, log-rates for poisson and a pre-softplus mean for negbin, so losses
can be mixed per column group without output activations.

## Usage

``` r
group_loss(yhat, y, type, nb_theta)
```

## Arguments

- yhat, y:

  Predicted and observed tensors.

- type:

  Loss type.

- nb_theta:

  Negative-binomial size parameter.

## Value

A scalar loss tensor.
