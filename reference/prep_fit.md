# Fit the data preparation for modelling

Learns from training data how attributes are encoded, transformed and
standardized and how time is scaled. The result is stored with the model
and reapplied unchanged to new data with
[`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md).

## Usage

``` r
prep_fit(
  data,
  keys,
  time,
  attributes,
  types = NULL,
  transform = NULL,
  residuals = NULL,
  loss = NULL,
  max_levels = 7L,
  covariates = NULL
)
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

- types, transform, residuals:

  Optional data types and overrides named by attribute, see
  [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).

- loss:

  Optional loss overrides, see
  [`resolve_loss()`](https://impala-consortium.github.io/qtldeep/reference/resolve_loss.md).

- max_levels:

  Largest number of levels of a nominal attribute.

- covariates:

  Covariate columns, constant within each participant.

## Value

A `qtldeep_prep` object.

## Details

- Numeric attributes are transformed (`"log"`: `log(x + offset)` with
  half the smallest positive training value as offset, so zeros stay
  finite; `"sqrt"`; `"none"`) and standardized. Attributes trained with
  the Poisson loss keep their counts.

- `"ordinal"` attributes are coded by rank and standardized.

- `"binary"` attributes are coded 0 and 1, `"nominal"` attributes as one
  indicator per level; neither is standardized.

Means and standard deviations are taken from observed values.

Covariates are encoded like attributes of the same kind, without a limit
on levels and without a transformation; numeric and ordinal covariates
are standardized. Levels of categorical covariates and of binary and
nominal attributes are checked, see
[`check_levels()`](https://impala-consortium.github.io/qtldeep/reference/check_levels.md).
