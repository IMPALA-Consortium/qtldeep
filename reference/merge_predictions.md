# Match observations and predictions by identifier columns

Observations are encoded with
[`encode_attributes()`](https://impala-consortium.github.io/qtldeep/reference/encode_attributes.md).
Predictions are read from the attribute column, or for nominal
attributes from the level columns `<attribute>_<level>`; predictions of
binary and nominal attributes are probabilities, and the level
probabilities of a nominal attribute sum to 1.

## Usage

``` r
merge_predictions(data, predictions, keys, types, levels)
```

## Arguments

- data, predictions:

  Data frames with the `keys` and attribute columns.

- keys:

  Named identifier columns: `site_id`, `subject_id`, `visit`.

- types, levels:

  Data types and levels, see
  [`attribute_kinds()`](https://impala-consortium.github.io/qtldeep/reference/attribute_kinds.md).

## Value

A list with `ids` (site, patient and visit per row, ordered by patient
and visit) and the numeric matrices `obs` and `pred` with the columns of
[`attribute_columns()`](https://impala-consortium.github.io/qtldeep/reference/attribute_columns.md).
