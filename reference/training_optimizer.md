# Optimizer with decoupled weight decay

Optimizer with decoupled weight decay

## Usage

``` r
training_optimizer(parameters, lr, weight_decay)
```

## Arguments

- parameters:

  Network parameters.

- lr:

  Learning rate.

- weight_decay:

  Strength of the decoupled weight decay.

## Value

A torch AdamW optimizer.
