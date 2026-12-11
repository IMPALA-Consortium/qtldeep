# Data types of attributes

Derives the data type of every attribute from its column and `types`:
numeric attributes are `"continuous"` unless `types` names them
`"skewed"`, `"count"` or `"cumulative_count"`; ordered factors are
`"ordinal"`; other factors, character and logical columns are `"binary"`
with two levels and `"nominal"` with more. An ordered factor typed
`"binary"` or `"nominal"` is treated as unordered.

## Usage

``` r
attribute_kinds(data, attributes, types = NULL)
```

## Arguments

- data:

  Data frame.

- attributes:

  Attribute columns.

- types:

  Optional data types named by attribute.

## Value

A list with `types`, the data type named by attribute, and `levels`, the
levels of every categorical attribute.

## Details

Levels are the factor levels, `FALSE` and `TRUE` for logical columns and
the sorted values of character columns. The second level of a binary
attribute is coded 1.
