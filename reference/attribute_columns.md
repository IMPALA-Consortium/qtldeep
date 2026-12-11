# Columns of the encoded attributes

Columns of the encoded attributes

## Usage

``` r
attribute_columns(types, levels)
```

## Arguments

- types:

  Data type named by attribute, see
  [`attribute_kinds()`](https://impala-consortium.github.io/qtldeep/reference/attribute_kinds.md).

- levels:

  Levels of the categorical attributes.

## Value

A character vector with the attribute of every column, named by column:
the attribute name, or `<attribute>_<level>` for each level of a nominal
attribute.
