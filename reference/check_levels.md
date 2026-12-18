# Check the levels of categorical columns in training data

Warns once for all levels with fewer than `min_level_participants`
participants. With `check_sites`, levels at a single site are an error
and levels at fewer than `min_level_sites` sites give a warning.

## Usage

``` r
check_levels(data, columns, levels, keys, what, check_sites = FALSE)
```

## Arguments

- data:

  Training data.

- columns:

  Categorical columns to check.

- levels:

  Levels named by column.

- keys:

  Named identifier columns.

- what:

  `"Attribute"` or `"Covariate"`, used in messages.

- check_sites:

  Also check the number of sites per level.

## Value

`NULL`, invisibly.
