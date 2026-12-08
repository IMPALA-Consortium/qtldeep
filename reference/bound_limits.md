# Hide deviation-score limits below the score's lower bound

Hide deviation-score limits below the score's lower bound

## Usage

``` r
bound_limits(lim, transform)
```

## Arguments

- lim:

  Output of
  [`funnel_limits()`](https://impala-consortium.github.io/qtldeep/reference/funnel_limits.md).

- transform:

  Deviation-score transform; scores are bounded at 0 unless
  `transform = "log"`.

## Value

`lim` without unreachable limits.
