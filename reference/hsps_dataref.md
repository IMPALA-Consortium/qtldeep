# Reference to the original data

Scores keep summaries, learned parameters and residuals, but not the
observed data. Like `simaerep::orivisit()`, an `hsps_dataref` stores the
name of the object passed as `data` together with a fingerprint (number
of rows, columns and per-column sums), so the data can be retrieved
again with
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html). The
object is looked up by name in `env`; pass `data` instead when it is not
available there, e.g. inside a function, or when the original call used
an expression rather than a name. Retrieved or passed data must match
the fingerprint.

## Usage

``` r
# S3 method for class 'hsps_dataref'
as.data.frame(
  x,
  row.names = NULL,
  optional = FALSE,
  ...,
  data = NULL,
  env = parent.frame()
)

# S3 method for class 'hsps_dataref'
print(x, ...)
```

## Arguments

- x:

  An `hsps_dataref` object.

- row.names, optional:

  Unused; part of the
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  generic.

- ...:

  Unused.

- data:

  Optional data frame to use instead of the lookup.

- env:

  Environment to look the data up in.

## Value

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the data frame; [`print()`](https://rdrr.io/r/base/print.html) returns
`x` invisibly.
