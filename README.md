# qtldeep

<!-- badges: start -->
[![R-CMD-check](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/R-CMD-check.yaml)
[![test-coverage](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/test-coverage.yaml)
[![pkgdown](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/IMPALA-Consortium/qtldeep/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

**Assumption-Agnostic Deep Learning Framework for Holistic Clinical Trial Monitoring**

`qtldeep` implements a non-parametric, hierarchical anomaly-detection
framework for centralized clinical trial monitoring, in the spirit of
risk-based monitoring (ICH E6(R3)). It combines:

1. **Hierarchical, non-parametric, multi-dimensional deviation scoring** —
   visit-level residuals between observed values and model reconstructions
   are direction-masked, weighted (identity / variance / Mahalanobis) and
   condensed into a scalar score, then aggregated to patient and site levels
   with robust operators (mean, trimmed mean, median, sum, max).
2. **Deep learning prediction models** — a feed-forward autoencoder and a
   long short-term memory (LSTM) sequence-to-sequence autoencoder built on
   [`torch`](https://torch.mlverse.org/) that learn the joint temporal
   distribution of numeric, binary, nominal and ordinal attributes without
   distributional assumptions.

Site-level alerts are triggered against validation-calibrated empirical
quantile thresholds (with optional cross-validated tuning of the tail
probability), can be recalibrated on rolling windows as adjudicated data
accrue, and support drill-down diagnostics from site to patient to visit to
attribute. The framework covers QTL surveillance, KRI monitoring and
statistical data monitoring across program, study, site and participant
levels.

By default, site scores are funnel z-scores that account for site exposure
and are flagged at fixed cut-offs (-3, -2, 2, 3); the paper's empirical
quantile scoring is available with `method = quantile_threshold()`. Model
fitting and
scoring are separate: `autoencoder()` fits the model and `score()` scores
it. The scoring layer, `hsps()` (hierarchical study prediction scores),
accepts predictions from any model; see `vignette("funnel-scoring")` and
`vignette("ecdf-scoring")`. Binary, nominal and ordinal attributes are
shown in `vignette("categorical-attributes")`.

## Installation

```r
# from the package source directory
install.packages("torch")
torch::install_torch()
devtools::install("path/to/qtldeep")
```

## Quick start

```r
library(qtldeep)

# simulate a trial with 3 under-reporting sites
sim <- simulate_trial(n_sites = 24, subjects_per_site = 25, n_visits = 6,
                      anomaly = "under", seed = 42)

# fit the LSTM autoencoder (3-run ensemble), then score its predictions;
# scores keep summaries only; `trial` is referenced by name, not copied
trial <- sim$data
# epochs reduced from the default derived from the data to shorten runtime
m <- autoencoder(trial,
                 time = "day",
                 attributes = sim$attributes$name,
                 n_runs = 3, seed = 123,
                 model = lstm(epochs = 15))
scr <- score(m, directions = c(rep("two-sided", 4), "under", "under"))
scr
plot(scr)

# per-attribute signed z-scores
plot(scr, "site_attribute_funnel")

# trajectories of flagged sites and cumulative counts with expected values
flagged <- scr$flags$site_id[scr$flags$flagged]
pred <- predict(m, trial)
plot(scr, "spaghetti", flags_from = "count1", site_id = flagged)
plot(scr, "cumcounts", attribute = "count1", predictions = pred)

# inspect a flagged site (patients, attributes), then its top patient
dd <- inspect(scr, site_id = flagged[1])
print(dd, top_patients = 3)
inspect(scr, patient_id = dd$patients$patient_id[1])

# visit-level scores from the stored residuals
as.data.frame(scr, site_id = flagged[1])

# the paper's empirical quantile scoring of the same model
plot(score(m, method = quantile_threshold(q = 0.9)))
```

## Package map

| Function | Purpose |
|---|---|
| `autoencoder()` | fit a feed-forward or LSTM autoencoder (ensemble); `predict()` |
| `lstm()`, `feedforward()` | model and training settings for `autoencoder()` |
| `attribute_settings()` | data types and per-attribute transformation, loss and scoring method |
| `score()` | score a fitted model with `hsps()` |
| `hsps()` | hierarchical study prediction scores for predictions from any model |
| `funnel()`, `quantile_threshold()` | scoring method settings for `hsps()` and `score()` |
| `plot()` | funnel scores: `what =` site/patient (attribute) funnels, spaghetti, cumulative counts; ECDF scores: sorted site scores |
| `inspect()` | site or patient alert -> patients or visits, attributes |
| `as.data.frame()` | visit-level scores, contributions and residuals from a scoring result |
| `recalibrate_rolling()` | rolling-window updates of the ECDF threshold |
| `simulate_trial()` / `benchmark()` | simulation-based evaluation (Section 3) |

## Contributing

See [ADR-0001: Quality control and way of working](adr/0001-quality-control-and-way-of-working.md)
for branching, required checks, qcthat test linking, code style and test
coverage.
