# Match observations and predictions by identifier columns

Match observations and predictions by identifier columns

## Usage

``` r
merge_predictions(data, predictions, keys, attributes)
```

## Arguments

- data, predictions:

  Data frames with the `keys` and `attributes` columns.

- keys:

  Named identifier columns: `site_id`, `subject_id`, `visit`.

- attributes:

  Attribute columns.

## Value

A list with `ids` (site, patient and visit per row, ordered by patient
and visit) and the numeric matrices `obs` and `pred`.
