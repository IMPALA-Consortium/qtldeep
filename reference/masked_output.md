# Predict every value while it is masked

Runs one pass per mask of
[`prediction_masks()`](https://impala-consortium.github.io/qtldeep/reference/prediction_masks.md)
and keeps from each pass the outputs of the values it masked.

## Usage

``` r
masked_output(run, input, masks, column_attribute, fill, reverse = FALSE)
```

## Arguments

- run:

  Function of the network input returning the network output, with the
  column positions of the input.

- input:

  Network input.

- masks:

  Masks of the passes, see
  [`prediction_masks()`](https://impala-consortium.github.io/qtldeep/reference/prediction_masks.md).

- column_attribute:

  Position of the attribute of every column.

- fill:

  Fill value of every column, a tensor.

- reverse:

  Outputs are in reverse time order.

## Value

The combined output tensor.
