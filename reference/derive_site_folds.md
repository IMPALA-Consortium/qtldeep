# Number of folds of sites derived from the number of sites

Number of folds of sites derived from the number of sites

## Usage

``` r
derive_site_folds(n_sites, site_folds = NULL)
```

## Arguments

- n_sites:

  Number of sites.

- site_folds:

  Number of folds set by the user, or `NULL`.

## Value

The number of folds: `site_folds` if given, otherwise 5, one site per
fold below 10 sites, and 0 (no cross-fitting) below 4 sites.
