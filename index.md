# qtldeep

**Assumption-Agnostic Deep Learning Framework for Holistic Clinical
Trial Monitoring**

`qtldeep` is an R implementation of the monitoring framework proposed by
Yin, Wu and Lin (2026) in *Therapeutic Innovation & Regulatory Science*.
The paper addresses centralized monitoring in the risk-based monitoring
paradigm of ICH E6(R3): detecting systematic problems at trial sites,
such as under-reported adverse events or drifting lab values, across
many data types at once and without assuming a distribution for any of
them. It proposes two components:

1.  **Hierarchical, non-parametric deviation scoring** — visit-level
    residuals between observed values and model predictions are
    direction-masked, weighted (identity / variance / Mahalanobis) and
    condensed into one score per visit, then aggregated to patients and
    sites with robust operators (mean, trimmed mean, median, sum, max).
    Sites are flagged above an empirical quantile of the site scores,
    with optional cross-validated tuning of the tail probability and
    rolling recalibration as data accrue. Every alert can be traced back
    from site to patient, visit and attribute.
2.  **Deep learning prediction models** — a feed-forward autoencoder and
    a long short-term memory (LSTM) sequence-to-sequence autoencoder
    that learn the joint temporal pattern of the attributes and supply
    the expected values.

`qtldeep` implements both, with the models built on
[`torch`](https://torch.mlverse.org/), and extends the framework:

- **Funnel scoring by default.** Site scores are funnel z-scores that
  account for site exposure and overdispersion and are flagged at fixed
  limits (-3, -2, 2, 3), with a signed z-score per site and attribute
  that tells under- from over-reporting. The paper’s empirical quantile
  scoring is available with `method = quantile_threshold()`; see
  [`vignette("funnel-scoring")`](https://impala-consortium.github.io/qtldeep/articles/funnel-scoring.md)
  and
  [`vignette("ecdf-scoring")`](https://impala-consortium.github.io/qtldeep/articles/ecdf-scoring.md).
- **Scoring for any model.** Model fitting and scoring are separate:
  [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
  fits a model and
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
  scores it, while the scoring layer,
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  (hierarchical study prediction scores), accepts predictions from any
  model, from a study mean to a regression.
- **Data types.** Continuous, skewed (log scale), count, cumulative
  count, binary, nominal and ordinal attributes, each with its own
  transformation, loss and scoring method; see
  [`vignette("categorical-attributes")`](https://impala-consortium.github.io/qtldeep/articles/categorical-attributes.md).
- **Training safeguards.** Model settings derived from the size of the
  data, weight decay, early stopping and optional leave-site-out
  cross-fitting; see
  [`vignette("model-training")`](https://impala-consortium.github.io/qtldeep/articles/model-training.md).

## Installation

``` r

# from the package source directory
install.packages("torch")
torch::install_torch()
devtools::install("path/to/qtldeep")
```

## Example

### A simulated trial

[`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md)
simulates a trial with known anomalies. Here 3 of 30 sites under-report
adverse events (`count1`) and a binary event (`bin1`); sites enroll 4 to
61 participants, and 5% of the participants leave the trial at each
visit:

``` r

library(qtldeep)
library(dplyr)

set.seed(42)
site_sizes <- round(rlnorm(30, meanlog = log(12), sdlog = 0.7)) + 2
sim <- simulate_trial(n_sites = 30, subjects_per_site = site_sizes,
                      n_visits = 8, anomaly = "under",
                      anomaly_fraction = 0.1, counts = "per_visit",
                      dropout = 0.05, seed = 42)

trial <- sim$data
attrs <- sim$attributes$name
types <- setNames(sim$attributes$type, attrs)
under_reporting_sites <- names(sim$site_labels)[sim$site_labels]
under_reporting_sites
#> [1] "S001" "S005" "S017"
```

### Fit an autoencoder

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
fits an LSTM autoencoder by default. Epochs and batch size are derived
from the size of the data, and training stops early on held-out
participants:

``` r

m <- autoencoder(trial, time = "day", attributes = attrs, types = types,
                 seed = 123, verbose = FALSE)

m
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 100 (derived) | batch size 20 (derived) 
#>   regularization: weight decay 1e-04 | held out 58 participants | best epoch 21 of max 100 | refit 
#>    attribute       type transform    loss residuals
#>        cont1 continuous      none   huber        sd
#>        cont2 continuous      none   huber        sd
#>        cont3 continuous      none   huber        sd
#>        cont4 continuous      none   huber        sd
#>       count1      count      none poisson   poisson
#>         bin1     binary indicator     bce     brier
#>   data: Reference to `trial` (3942 rows, 10 columns)
```

### Funnel scoring

[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
compares the observed values with the predictions of the model and rolls
the deviations up to participants and sites. The scores keep summaries
only; `trial` is referenced by name, not copied:

``` r

scr_lstm <- score(m, directions = c(rep("two-sided", 4), "under", "under"))
scr_lstm
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 30 | patients: 588 | visits: 3942 
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1      count      none   poisson
#>         bin1     binary indicator     brier
#>   flagged sites: 0 
#>   flagged site x attribute combinations: 7 
#>   flagged patients: 22 (13 higher, 9 lower than expected) 
#>   flagged patient x attribute combinations: 122
```

The site funnel summarizes all attributes at once. Each visit gets a
deviation score: its residuals, kept only in each attribute’s risk
direction and squared, are added up over the attributes. The score of a
site is the mean of its visit scores, compared with the number of visits
of the site; a site above the funnel deviates from the model more than
expected for its size:

``` r

plot(scr_lstm)
```

![](reference/figures/README-site-funnel-1.png)

The attribute funnels show the signed z-score of every site and
attribute against its number of visits; the limits widen for small
sites. Two of the three under-reporting sites, S001 and S005, fall below
the lower limit for `count1`; S017 stays just inside it:

``` r

plot(scr_lstm, "site_attribute_funnel")
```

![](reference/figures/README-attribute-funnel-1.png)

The cumulative counts per participant show observed counts (solid) and
the expected counts of the model (dashed) against the study mean (gold):

``` r

pred_lstm <- predict(m, trial)
plot(scr_lstm, "cumcounts", attribute = "count1", predictions = pred_lstm,
     site_id = under_reporting_sites)
```

![](reference/figures/README-cumcounts-1.png)

The expected counts stay close to the observed ones, far below the study
mean: the autoencoder sees the counts it reconstructs and partly learns
the under-reporting of these sites.
[`vignette("model-training")`](https://impala-consortium.github.io/qtldeep/articles/model-training.md)
shows how to score every site with a model that was not trained on it.

[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
drills down from a site to its patients and attributes, and from a
patient to its visits:

``` r

print(inspect(scr_lstm, site_id = "S005"), top_patients = 3)
#> Inspection of site 'S005' (hsps)
#>   Site deviation: mean 1.21, exposure 130, z = 0.46, flag +0 (not flagged) 
#>   Site is not flagged; attribute shares describe its own deviation, not an outlier.
#> 
#> Top patients:
#>  patient_id E_patient n_visits    z flag
#>    S005-003      4.35        8 1.90    0
#>    S005-002      3.10        8 1.16    0
#>    S005-007      3.17        8 1.10    0
#> 
#> Top attributes (signed funnel z-score; ratio to study mean contribution; share, %):
#>  attribute direction ratio share   metric      z flag
#>     count1     under 1.012  17.2 -0.35346 -3.513   -2
#>       bin1     under 0.803  13.6 -0.28391 -2.036   -1
#>      cont2 two-sided 0.934  15.9  0.05673  1.509    0
#>      cont4 two-sided 1.045  17.8  0.03593 -1.030    0
#>      cont1 two-sided 1.128  19.2  0.00331  0.516    0
#>      cont3 two-sided 0.960  16.3 -0.02739 -0.151    0
```

`method = quantile_threshold()` scores the same model with the paper’s
empirical quantile thresholds instead; see
[`vignette("ecdf-scoring")`](https://impala-consortium.github.io/qtldeep/articles/ecdf-scoring.md).

### Predictions from any model

[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
scores predictions from any model and returns the same kind of result as
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md),
with the same plots and drill-down. Here the prediction is the study
mean of every attribute at each visit:

``` r

pred_mean <- trial |>
  mutate(across(all_of(attrs), \(x) mean(x, na.rm = TRUE)), .by = visit)

scr_mean <- hsps(trial, pred_mean, attributes = attrs, types = types,
                 directions = c(rep("two-sided", 4), "under", "under"))

scr_mean
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 30 | patients: 588 | visits: 3942 
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1      count      none   poisson
#>         bin1     binary indicator     brier
#>   flagged sites: 2 
#>    higher than expected:
#>    - S001 (score 3.218)
#>    - S005 (score 2.576)
#>   flagged site x attribute combinations: 11 
#>   flagged patients: 22 (12 higher, 10 lower than expected) 
#>   flagged patient x attribute combinations: 174
```

## Package map

| Function | Purpose |
|----|----|
| [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md) | fit a feed-forward or LSTM autoencoder (ensemble, optional cross-fitting); [`predict()`](https://rdrr.io/r/stats/predict.html) |
| [`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md), [`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md) | model and training settings for [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md) |
| [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md) | data types and per-attribute transformation, loss and scoring method |
| [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md) | score a fitted model with [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md) |
| [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md) | hierarchical study prediction scores for predictions from any model |
| [`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md), [`quantile_threshold()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md) | scoring method settings for [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md) and [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md) |
| [`plot()`](https://rdrr.io/r/graphics/plot.default.html) | funnel scores: `what =` site/patient (attribute) funnels, spaghetti, cumulative counts, alluvial; ECDF scores: sorted site scores |
| [`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md) | site or patient alert -\> patients or visits, attributes |
| [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) | visit-level scores, contributions and residuals from a scoring result |
| [`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md) | rolling-window updates of the ECDF threshold |
| [`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md) / [`benchmark()`](https://impala-consortium.github.io/qtldeep/reference/benchmark.md) | simulation-based evaluation |

## Reference

Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
holistic clinical trial monitoring. *Therapeutic Innovation & Regulatory
Science*. 2026;60(3):782-797.
<https://doi.org/10.1007/s43441-026-00915-1>

## Contributing

See [ADR-0001: Quality control and way of
working](https://impala-consortium.github.io/qtldeep/adr/0001-quality-control-and-way-of-working.md)
for branching, required checks, qcthat test linking, code style and test
coverage. Edit `README.Rmd` and rebuild `README.md` with
`devtools::build_readme()`.
