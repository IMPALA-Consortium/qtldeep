# Assign sites to folds of similar size

Sites are ordered by their number of participants, ties at random, and
dealt to the folds back and forth (1, 2, ..., k, k, ..., 2, 1, ...), so
folds get similar numbers of participants. The fold labels are permuted
at random.

## Usage

``` r
assign_site_folds(site_id, k)
```

## Arguments

- site_id:

  Site of every participant.

- k:

  Number of folds.

## Value

An integer vector with the fold of every site, named by site.
