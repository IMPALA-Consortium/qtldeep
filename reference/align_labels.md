# Align site labels with site scores

Align site labels with site scores

## Usage

``` r
align_labels(labels, site_scores)
```

## Arguments

- labels:

  Logical or 0/1 site labels, named by site or in the order of
  `site_scores`.

- site_scores:

  Site scores, named by site where possible.

## Value

`labels` in the order of `site_scores`; errors if a site has no label.
