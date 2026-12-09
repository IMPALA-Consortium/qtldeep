# Fit the data preparation for modelling

Learns from training data how attributes are transformed and
standardized and how time is scaled. The result is stored with the model
and reapplied unchanged to new data with
[`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md).
See ADR-0011.

## Usage

``` r
prep_fit(data, keys, time, attributes, types = NULL)
```

## Arguments

- data:

  Data frame with one row per participant and visit.

- keys:

  Named identifier columns: `site_id`, `subject_id`, `visit`.

- time:

  Column with the visit date or study day.

- attributes:

  Attribute columns.

- types:

  Named character vector of data types, `"continuous"` or `"skewed"`;
  attributes not named are continuous.

## Value

A `qtldeep_prep` object.

## Details

- `"continuous"` attributes are standardized.

- `"skewed"` (positive and skewed) attributes are log-transformed,
  `log(x + offset)`, before standardization. The offset is half the
  smallest positive training value, so zeros, also in new data, stay
  finite.

Means and standard deviations are taken from observed values.
