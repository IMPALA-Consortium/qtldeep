# Transformation, loss and scoring method of every attribute

Starts from the defaults of each data type and applies the overrides.

## Usage

``` r
resolve_settings(
  types,
  transform = NULL,
  residuals = NULL,
  loss = NULL,
  with_loss = TRUE
)
```

## Arguments

- types:

  Data types named by attribute.

- transform, residuals:

  Optional overrides named by attribute.

- loss:

  Optional loss override, see
  [`resolve_loss()`](https://impala-consortium.github.io/qtldeep/reference/resolve_loss.md).

- with_loss:

  Include the loss; `FALSE` for scoring only.

## Value

A data frame with `attribute`, `type`, `transform`, `loss` (with
`with_loss`), `residuals` and `overridden`, the settings that differ
from the defaults of the type.
