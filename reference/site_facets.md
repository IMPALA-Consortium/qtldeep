# Facet labels with site z-score and patient count

Facet labels with site z-score and patient count

## Usage

``` r
site_facets(site, selected, site_scores, patient_id, patient_site = site)
```

## Arguments

- site:

  Site per row.

- selected:

  Selected sites, in facet order.

- site_scores:

  Data frame with `site_id` and `z`.

- patient_id:

  Patient identifiers used for counting.

- patient_site:

  Site of each `patient_id`.

## Value

A factor of labels `"site\nz = .., N = .."`.
