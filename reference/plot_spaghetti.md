# Patient trajectories over visits

Draws every patient as a line over visits, with the study mean per visit
in gold. With `site_id`, each site gets its own facet: all other
patients stay in the background in grey and the site's patients are
coloured by their patient flag or by the site flag. Facet labels show
the site z-score and number of patients.

## Usage

``` r
plot_spaghetti(
  x,
  values_from = NULL,
  flags_from = NULL,
  site_id = NULL,
  colour_by = c("patient", "site"),
  show_predicted = FALSE,
  data = NULL,
  predictions = NULL,
  env = parent.frame()
)
```

## Arguments

- x:

  An `hsps_funnel` object from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- values_from:

  Column of the data to plot; defaults to `flags_from`.

- flags_from:

  Scored attribute whose flags colour the patients. `NULL` plots the
  transformed visit deviation score and colours by the deviation-score
  funnel flags.

- site_id:

  Optional site identifier(s), one facet per site.

- colour_by:

  Colour highlighted patients by their own flag (`"patient"`) or by
  their site's flag (`"site"`).

- show_predicted:

  Add `predictions` of highlighted patients as dashed lines; needs
  `site_id` and `values_from` equal to `flags_from`. Reconstruction
  models (autoencoders, PCA) see the value they predict and largely
  follow it, site shifts included; predictions from models that do not
  see it (e.g. regression) show the expected level.

- data:

  Data used for scoring; looked up by name in `env` when `NULL`.

- predictions:

  Optional predictions with the identifier and attribute columns used in
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
  on the data scale.

- env:

  Environment to look up `data` in.

## Value

A `ggplot` object.

## Details

Values come from the data used for scoring, retrieved through its
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)
(or passed as `data`), so any column can be plotted, e.g. raw ALT while
flags come from the scored log ALT.
