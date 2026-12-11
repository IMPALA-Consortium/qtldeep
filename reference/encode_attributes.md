# Encode attributes as numbers

Numeric attributes are kept, ordinal attributes become their rank 1 to
k, binary attributes 0 and 1, and nominal attributes one indicator per
level. Missing values stay missing, in all indicators of a nominal
attribute.

## Usage

``` r
encode_attributes(data, types, levels)
```

## Arguments

- data:

  Data frame.

- types:

  Data type named by attribute, see
  [`attribute_kinds()`](https://impala-consortium.github.io/qtldeep/reference/attribute_kinds.md).

- levels:

  Levels of the categorical attributes.

## Value

A numeric matrix with the columns of
[`attribute_columns()`](https://impala-consortium.github.io/qtldeep/reference/attribute_columns.md).
