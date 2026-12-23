# Simulate a hierarchical clinical trial with injectable anomalies

Generates a synthetic trial with a study/site/subject/visit hierarchy
and a mixture of continuous (AR(1) longitudinal), count (Poisson events
per visit, given per visit or cumulatively per subject) and binary
(Bernoulli, logical) attributes, modeled on real-world trial structures.
A fraction of sites can be made anomalous via under-reporting,
over-reporting, gradual drift or abrupt shifts, enabling benchmark
evaluations.

## Usage

``` r
simulate_trial(
  n_sites = 20L,
  subjects_per_site = 30L,
  n_visits = 8L,
  p_cont = 4L,
  p_count = 1L,
  p_binary = 1L,
  anomaly = c("under", "over", "drift", "shift", "none", "swap", "permute", "resample",
    "repeat_first"),
  anomaly_fraction = 0.15,
  effect_size = 2,
  rho = 0.4,
  correlation = 0,
  counts = c("cumulative", "per_visit"),
  dropout = 0,
  seed = NULL
)
```

## Arguments

- n_sites:

  Number of investigator sites.

- subjects_per_site:

  Number of subjects enrolled per site: one number for all sites or one
  per site.

- n_visits:

  Number of scheduled visits per subject.

- p_cont, p_count, p_binary:

  Number of continuous, count and binary attributes.

- anomaly:

  Anomaly pattern to inject: `"under"` (under-reporting of
  counts/binaries), `"over"` (over-reporting), `"drift"` (gradual
  temporal drift of continuous attributes), `"shift"` (abrupt level
  shift of continuous attributes) or `"none"`. The following patterns
  make the first continuous attribute wrong but plausible, keeping its
  distribution: `"swap"` (values swapped between the participants of a
  site at each visit), `"permute"` (a participant's visits permuted),
  `"resample"` (values drawn from the study distribution) and
  `"repeat_first"` (the first value repeated at all visits).

- anomaly_fraction:

  Fraction of sites that are anomalous.

- effect_size:

  Magnitude of the injected anomaly, in standard units.

- rho:

  Within-subject temporal correlation of continuous attributes.

- correlation:

  Correlation between the continuous attributes, from 0 (default,
  independent) to below 1, through a common component of participant
  effects and visit values.

- counts:

  Give counts `"cumulative"`ly per subject (default) or `"per_visit"`.

- dropout:

  Probability that a subject leaves the trial at each visit after the
  first; the remaining visits are not recorded. 0 (default) keeps all
  visits.

- seed:

  Optional random seed.

## Value

An object of class `qtldeep_sim`: a list with `data` (data frame:
`site_id`, `subject_id`, `visit`, `day` (study day, visits every 14
days), then attribute columns), `site_labels` (named logical vector,
`TRUE` = anomalous site), `attributes` (data frame of attribute names
and data types, usable as `types`, see
[`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md))
and simulation parameters.
