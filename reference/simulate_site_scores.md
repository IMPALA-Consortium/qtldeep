# Site scores for benchmarking

Rolls visit deviation scores up to sites with plain means at both
levels, so benchmarks compare scoring quality rather than aggregation
tuning.

## Usage

``` r
simulate_site_scores(vs, seqs)
```

## Arguments

- vs:

  A `hsps_visit_deviation_scores` object.

- seqs:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md)
  the scores were computed from.

## Value

Site-level scores from
[`aggregate_site()`](https://impala-consortium.github.io/qtldeep/reference/aggregate_site.md).
