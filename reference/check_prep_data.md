# Check data against the data requirements (ADR-0009)

Check data against the data requirements (ADR-0009)

## Usage

``` r
check_prep_data(data, keys, time, attributes, types)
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

  Data type of every attribute.

## Value

`data`, invisibly; errors name the offending participants and visits.
