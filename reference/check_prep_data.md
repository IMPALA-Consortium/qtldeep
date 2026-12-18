# Check data against the data requirements

Check data against the data requirements

## Usage

``` r
check_prep_data(
  data,
  keys,
  time,
  attributes,
  settings,
  covariates = character()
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

- settings:

  Settings of every attribute, see
  [`resolve_settings()`](https://impala-consortium.github.io/qtldeep/reference/resolve_settings.md).

- covariates:

  Covariate columns, constant within each participant.

## Value

`data`, invisibly; errors name the offending participants and visits.
