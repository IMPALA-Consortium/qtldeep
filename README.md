# qtldeep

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
   distribution of all numeric variables without distributional assumptions.

Site-level alerts are triggered against validation-calibrated empirical
quantile thresholds (with optional cross-validated tuning of the tail
probability), can be recalibrated on rolling windows as adjudicated data
accrue, and support drill-down diagnostics from site to patient to visit to
attribute. The framework covers QTL surveillance, KRI monitoring and
statistical data monitoring across program, study, site and participant
levels.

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

# end-to-end monitoring with the LSTM autoencoder (3-run ensemble)
mon <- monitor(sim$data,
               attributes = sim$attributes$name,
               directions = c(rep("two-sided", 4), "under", "under"),
               weight = "variance",
               labels = sim$site_labels,
               n_runs = 3, seed = 123,
               model_args = list(epochs = 15))
mon
plot(mon)

# drill down on a flagged site: patients -> visits -> attributes
dd <- drill_down(mon, site_id = mon$flags$site_id[mon$flags$flagged][1])
dd
```

## Package map

| Function | Purpose |
|---|---|
| `prep_sequences()` | long-format data -> normalized, padded per-subject sequences |
| `ae_fit()` / `lstm_ae_fit()` | train autoencoders (torch) |
| `reconstruct()` | per-visit reconstructions |
| `deviation_scores_visit()` | Eq. 1-3: masked, weighted visit scores |
| `aggregate_patient()` / `aggregate_site()` | Eq. 4-5: hierarchical aggregation |
| `calibrate_threshold()` / `flag_sites()` | Eq. 6-8: ECDF thresholding and flagging |
| `recalibrate_rolling()` | rolling-window threshold updates |
| `drill_down()` | site alert -> patients, visits, attributes |
| `monitor()` | end-to-end pipeline |
| `simulate_trial()` / `benchmark()` | simulation-based evaluation (Section 3) |
