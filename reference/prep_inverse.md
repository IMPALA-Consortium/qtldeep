# Return model outputs to the data scale

Reverses the standardization and the transformation, e.g.
`exp(z * scale + center) - offset` for `"log"`. Outputs of attributes
trained with the Poisson loss are log expected counts and become
expected counts. Outputs of binary attributes are logits and become
probabilities; outputs of nominal attributes become a probability per
level with the softmax.

## Usage

``` r
prep_inverse(prep, z)
```

## Arguments

- prep:

  A `qtldeep_prep` object.

- z:

  Matrix of model outputs, one column per encoded column.

## Value

A data frame with one column per attribute: values on the data scale,
ordinal rank scores, the probability of the second level of a binary
attribute, or the most likely level of a nominal attribute, followed by
its level probabilities `<attribute>_<level>`.
