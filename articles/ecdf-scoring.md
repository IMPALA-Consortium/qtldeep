# Empirical quantile (ECDF) scoring

``` r

library(qtldeep)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(tidyr)
library(purrr)
library(ggplot2)
```

Empirical quantile scoring is the reference method of Yin, Wu and Lin
(2026). It rolls visit deviation scores up the trial hierarchy and flags
the sites with the highest scores:

1.  **Participant score:** the visit deviation scores of each
    participant are combined with $`g_1`$ (mean, median, sum or
    maximum).
2.  **Site score:** the participant scores of each site are combined
    with $`g_2`$ (mean, trimmed mean or median).
3.  **Threshold:** $`\alpha`$ is the empirical $`q`$-quantile of all
    site scores, the smallest score with a share $`q`$ of sites at or
    below it. $`q`$ is set by the user or tuned by cross-validation
    against known site labels.
4.  **Flags:** sites scoring above $`\alpha`$ are flagged.

Use it to reproduce and benchmark the reference method. Funnel scoring,
shown in
[`vignette("funnel-scoring")`](https://impala-consortium.github.io/qtldeep/articles/funnel-scoring.md),
is the default because it corrects for site size; section 9 shows why
that matters.

## 1. Data: clindata

`clindata` holds anonymized trial data in the gsm “rawplus” format:
1,301 participants at 176 sites. We use three labs (ALT, AST, albumin)
and the number of treatment-emergent adverse events (AEs) between
scheduled visits, by default from baseline to week 48, where visits are
every 4 weeks.

``` r

week_of <- function(x) {
  case_when(
    x %in% c("Baseline/Day 1", "Day 1") ~ 0,
    grepl("^Week ", x) ~ suppressWarnings(as.numeric(sub("^Week ", "", x))),
    .default = NA_real_
  )
}
# LSTM runtime grows with sequence length; later visits are 8-weekly.
# A vignette may set `weeks` before this chunk to use other visits.
if (!exists("weeks")) weeks <- seq(0, 48, by = 4)
tests <- c(alt = "ALT (SGPT)", ast = "AST (SGOT)", alb = "Albumin-QT")

# Labs: one value per participant, visit and test. Visits with some labs
# missing stay in; the missing labs are left missing.
lab <- clindata::rawplus_lb |>
  filter(lbtstnam %in% tests, is.finite(siresn)) |>
  mutate(week = week_of(visnam), test = names(tests)[match(lbtstnam, tests)]) |>
  filter(week %in% weeks) |>
  summarise(value = mean(siresn), .by = c(subjid, week, test)) |>
  pivot_wider(names_from = test, values_from = value)

visits <- clindata::rawplus_visdt |>
  mutate(week = week_of(foldername), visit_dt = as.Date(visit_dt)) |>
  filter(week %in% weeks, !is.na(visit_dt)) |>
  select(subjid, week, visit_dt) |>
  arrange(subjid, visit_dt)

ae_starts <- clindata::rawplus_ae |>
  filter(treatmentemergent == "Y", !is.na(aest_dt)) |>
  transmute(subjid, aest_dt = as.Date(aest_dt))

# AEs starting after the previous visit and up to this visit count here.
ae_counts <- visits |>
  nest(.by = subjid, .key = "visit_tbl") |>
  inner_join(nest(ae_starts, .by = subjid, .key = "ae_tbl"), by = "subjid") |>
  mutate(n_ae = map2(visit_tbl, ae_tbl, \(v, a) {
    bins <- findInterval(a$aest_dt, v$visit_dt, left.open = TRUE)
    tabulate(bins + 1L, nbins = nrow(v))
  })) |>
  select(subjid, visit_tbl, n_ae) |>
  unnest(c(visit_tbl, n_ae)) |>
  select(subjid, week, n_ae)

trial <- lab |>
  inner_join(select(visits, subjid, week, visit_dt),
             by = c("subjid", "week")) |>
  left_join(ae_counts, by = c("subjid", "week")) |>
  inner_join(
    select(clindata::rawplus_dm, subjid, siteid, agerep, sex),
    by = "subjid"
  ) |>
  mutate(day = as.numeric(visit_dt - min(visit_dt)), .by = subjid) |>
  transmute(
    site_id = as.character(siteid),
    subject_id = subjid,
    visit = week,
    day,
    age = as.numeric(agerep),
    sex,
    alt,
    ast,
    alb,
    n_ae = coalesce(n_ae, 0L)
  )
attrs <- c("alt", "ast", "alb", "n_ae")
# Data types set how attributes are transformed, trained and scored; ALT and
# AST are positive and skewed and handled on the log scale.
types <- c(alt = "skewed", ast = "skewed", n_ae = "count")
skewed <- c("alt", "ast")
glimpse(trial)
#> Rows: 16,385
#> Columns: 10
#> $ site_id    <chr> "5", "5", "5", "5", "5", "5", "5", "5", "5", "5", "5", "5",…
#> $ subject_id <chr> "0496", "0496", "0496", "0496", "0496", "0496", "0496", "04…
#> $ visit      <dbl> 0, 4, 8, 12, 16, 20, 24, 28, 32, 36, 40, 44, 48, 0, 4, 8, 1…
#> $ day        <dbl> 0, 28, 56, 84, 113, 140, 168, 196, 224, 252, 280, 308, 324,…
#> $ age        <dbl> 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 33, 33,…
#> $ sex        <chr> "M", "M", "M", "M", "M", "M", "M", "M", "M", "M", "M", "M",…
#> $ alt        <dbl> 128.0, 143.0, 116.0, 85.0, 66.0, 64.0, 80.0, 77.0, 66.0, 66…
#> $ ast        <dbl> 43, 56, 44, 39, 26, 30, 36, 32, 30, 27, 25, 25, 24, 41, 48,…
#> $ alb        <dbl> 48.0, 50.0, 50.0, 47.0, 44.0, 49.0, 47.0, 48.0, 48.0, 49.0,…
#> $ n_ae       <int> 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 0, 0, 1, 1, 0,…
```

Site sizes are very uneven, from a handful of participants to dozens:

``` r

site_sizes <- trial |>
  distinct(site_id, subject_id) |>
  count(site_id, name = "n_patients")
summary(site_sizes$n_patients)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   2.000   4.000   7.381   8.000  69.000
ggplot(site_sizes, aes(n_patients)) +
  geom_histogram(binwidth = 2) +
  labs(x = "Participants per site", y = "Sites") +
  theme_minimal()
```

![](ecdf-scoring_files/figure-html/site-sizes-1.png)

## 2. Inject known anomalies

We add two kinds of site-level anomalies, so we know what should be
found:

- **ALT shift:** ALT doubles at three sites. AST is left alone, so the
  usual ALT/AST correlation breaks.
- **AE under-reporting:** three larger sites report only 10% of their
  AEs.

ALT and AST are declared positive and skewed in `types`, so models and
scores use them on the log scale, where doubling is a shift of +0.69 at
any ALT level. AEs are counts per visit (`n_ae`, type `"count"`),
modelled and scored on their own scale with the Poisson loss and Poisson
residuals.

``` r

set.seed(2024)
lab_sites <- site_sizes |>
  filter(between(n_patients, 8, 30)) |>
  pull(site_id) |>
  sample(3)
ae_sites <- site_sizes |>
  filter(between(n_patients, 30, 70), !site_id %in% lab_sites) |>
  pull(site_id) |>
  sample(3)

trial <- trial |>
  mutate(
    alt = if_else(site_id %in% lab_sites, alt * 2, alt),
    n_ae = if_else(site_id %in% ae_sites, rbinom(n(), n_ae, 0.1), n_ae)
  )

truth <- tibble(
  site_id = c(lab_sites, ae_sites),
  anomaly = rep(c("ALT shift", "AE under-reporting"), each = 3),
  attribute = rep(c("alt", "n_ae"), each = 3)
) |>
  left_join(site_sizes, by = "site_id")
truth
#> # A tibble: 6 × 4
#>   site_id anomaly            attribute n_patients
#>   <chr>   <chr>              <chr>          <int>
#> 1 104     ALT shift          alt                9
#> 2 8       ALT shift          alt               23
#> 3 172     ALT shift          alt               28
#> 4 62      AE under-reporting n_ae              33
#> 5 139     AE under-reporting n_ae              58
#> 6 140     AE under-reporting n_ae              69
```

AEs are a reporting risk only on the low side, so the AE attribute gets
`direction = "under"`; labs are two-sided.

``` r

directions <- c("two-sided", "two-sided", "two-sided", "under")
```

## 3. LSTM autoencoder

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
fits the LSTM autoencoder with the training settings from
[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and returns the model.
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
predicts with it and scores the reconstructions;
`method = quantile_threshold()` selects empirical quantile scoring and
holds its settings.

``` r

# epochs reduced from the default derived from the data to shorten runtime
m <- autoencoder(
  trial, time = "day", attributes = attrs, types = types,
  model = lstm(epochs = 20L, latent_dim = 4L, hidden_dim = 16L),
  seed = 1, verbose = FALSE
)
```

## 4. Score and flag sites

With $`q = 0.95`$, the threshold is the 95% quantile of all site scores,
so about 5% of sites are flagged.

``` r

scr_ecdf <- score(m, directions = directions,
                  method = quantile_threshold(q = 0.95))
scr_ecdf
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: median, alpha: 2.144, q: 0.95)
#>   sites: 176 | patients: 1299 | visits: 16385 
#>    attribute       type transform residuals
#>          alt     skewed       log        sd
#>          ast     skewed       log        sd
#>          alb continuous      none        sd
#>         n_ae      count      none   poisson
#>   log scale: alt (offset 3), ast (offset 3.5) 
#>   flagged sites: 8 of 176 
#>    - 25 (score 4.941)
#>    - 28 (score 4.126)
#>    - 145 (score 3.744)
#>    - 148 (score 2.821)
#>    - 81 (score 2.756)
#>    - 132 (score 2.575)
#>    - 52 (score 2.355)
#>    - 89 (score 2.202)
```

The plot sorts the site scores and draws the threshold:

``` r

plot(scr_ecdf)
```

![](ecdf-scoring_files/figure-html/ecdf-plot-1.png)

## 5. Aggregation

Without a choice of $`g_2`$, the site aggregation follows the reference
method’s site-size guideline: median below 5 participants, trimmed mean
for 5 to 9 and mean from 10. One aggregation is used for all sites, so
their scores stay comparable; it is the most common recommendation:

``` r

site_sizes |>
  mutate(recommended_g2 = case_when(n_patients >= 10 ~ "mean",
                                    n_patients >= 5 ~ "trimmed",
                                    .default = "median")) |>
  count(recommended_g2)
#> # A tibble: 3 × 2
#>   recommended_g2     n
#>   <chr>          <int>
#> 1 mean              35
#> 2 median            93
#> 3 trimmed           48
scr_ecdf$method$g2
#> [1] "median"
```

Other aggregations need no refit; scoring the same model again is
enough. The maximum per participant reacts to a single extreme visit,
the median per site is robust to a single extreme participant:

``` r

scr_max_median <- score(m, directions = directions,
                        method = quantile_threshold(q = 0.95, g1 = "max",
                                                    g2 = "median"))
scr_max_median
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: max, g2: median, alpha: 8.477, q: 0.95)
#>   sites: 176 | patients: 1299 | visits: 16385 
#>    attribute       type transform residuals
#>          alt     skewed       log        sd
#>          ast     skewed       log        sd
#>          alb continuous      none        sd
#>         n_ae      count      none   poisson
#>   log scale: alt (offset 3), ast (offset 3.5) 
#>   flagged sites: 8 of 176 
#>    - 25 (score 21.37)
#>    - 119 (score 12.24)
#>    - 9 (score 11.75)
#>    - 111 (score 11.67)
#>    - 52 (score 9.794)
#>    - 12 (score 9.695)
#>    - 57 (score 9.076)
#>    - 32 (score 8.581)
```

## 6. Top-k visit deviation scores

A visit deviation score sums the contributions of all attributes, so one
strongly deviating attribute can be diluted by many unremarkable ones.
With `top_k`, the visit deviation score is the mean of the $`k`$ largest
contributions instead. It needs equal weighting of attributes.

``` r

scr_top1 <- score(m, directions = directions,
                  method = quantile_threshold(q = 0.95, top_k = 1))
scr_top1
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: median, top_k: 1, alpha: 1.318, q: 0.95)
#>   sites: 176 | patients: 1299 | visits: 16385 
#>    attribute       type transform residuals
#>          alt     skewed       log        sd
#>          ast     skewed       log        sd
#>          alb continuous      none        sd
#>         n_ae      count      none   poisson
#>   log scale: alt (offset 3), ast (offset 3.5) 
#>   flagged sites: 8 of 176 
#>    - 28 (score 2.944)
#>    - 145 (score 2.832)
#>    - 25 (score 2.689)
#>    - 81 (score 1.956)
#>    - 148 (score 1.825)
#>    - 132 (score 1.643)
#>    - 52 (score 1.386)
#>    - 8 (score 1.351)
```

## 7. Threshold tuned by cross-validation

When some sites are known to be anomalous, $`q`$ can be tuned instead of
set: each candidate $`q`$ is evaluated on held-out sites, and the one
with the best F1 score (or precision, or recall) is used. Here the
injected anomalies serve as labels; in a real trial, labels come from
adjudicated findings.

``` r

site_labels <- scr_ecdf$site_scores |>
  mutate(anomalous = site_id %in% truth$site_id) |>
  pull(anomalous, name = site_id)
set.seed(1)
scr_tuned <- score(m, directions = directions,
                   method = quantile_threshold(labels = site_labels,
                                               metric = "f1"))
scr_tuned$threshold$q
#> [1] 0.74
```

``` r

ggplot(scr_tuned$threshold$cv, aes(q, value)) +
  geom_line() +
  geom_vline(xintercept = scr_tuned$threshold$q, linetype = 2) +
  labs(x = "Quantile q", y = "Cross-validated F1") +
  theme_minimal()
```

![](ecdf-scoring_files/figure-html/cv-curve-1.png)

## 8. Inspect a flagged site

[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
traces a site to its participants and attributes. ECDF scoring has no
per-attribute z-scores; attributes are ranked by their share of the
site’s deviation relative to the study.

``` r

top_site_id <- scr_ecdf$flags |>
  slice_max(score, n = 1, with_ties = FALSE) |>
  pull(site_id)
dd <- inspect(scr_ecdf, site_id = top_site_id)
dd
#> Inspection of site '25' (hsps_ecdf)
#>   Site score (g2 = median): 4.94, threshold 2.14 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits site_id
#>        0592      5.31       12      25
#>        0548      4.94       13      25
#>        0485      1.18       13      25
#> 
#> Top attributes (ratio to study mean contribution; share, %):
#>  attribute direction ratio share
#>        ast two-sided  3.51  32.5
#>        alt two-sided  3.21  29.8
#>        alb two-sided  2.50  23.2
#>       n_ae     under  1.56  14.5
plot(dd)
```

![](ecdf-scoring_files/figure-html/inspect-1.png)

## 9. Which injected anomalies are found?

Flag status of each injected site under each setting:

``` r

variants <- list(default = scr_ecdf, max_median = scr_max_median,
                 top1 = scr_top1, tuned = scr_tuned)

flag_status <- function(scr) {
  truth |>
    left_join(select(as_tibble(scr$flags), site_id, flagged),
              by = "site_id") |>
    pull(flagged)
}

truth |>
  select(site_id, anomaly, n_patients) |>
  bind_cols(map(variants, flag_status)) |>
  knitr::kable()
```

| site_id | anomaly            | n_patients | default | max_median | top1  | tuned |
|:--------|:-------------------|-----------:|:--------|:-----------|:------|:------|
| 104     | ALT shift          |          9 | FALSE   | FALSE      | FALSE | TRUE  |
| 8       | ALT shift          |         23 | FALSE   | FALSE      | TRUE  | TRUE  |
| 172     | ALT shift          |         28 | FALSE   | FALSE      | FALSE | TRUE  |
| 62      | AE under-reporting |         33 | FALSE   | FALSE      | FALSE | FALSE |
| 139     | AE under-reporting |         58 | FALSE   | FALSE      | FALSE | FALSE |
| 140     | AE under-reporting |         69 | FALSE   | FALSE      | FALSE | FALSE |

Flagged sites without an injected anomaly:

``` r

variants |>
  map_int(\(scr) sum(scr$flags$flagged &
                       !scr$flags$site_id %in% truth$site_id))
#>    default max_median       top1      tuned 
#>          8          8          7         42
```

The spread of site scores is much larger for small sites, so a single
quantile threshold mostly catches small sites, and large sites with a
real anomaly can stay below it:

``` r

scr_ecdf$site_scores |>
  left_join(select(as_tibble(scr_ecdf$flags), site_id, flagged),
            by = "site_id") |>
  ggplot(aes(n_patients, E_site, colour = flagged)) +
  geom_point() +
  geom_hline(yintercept = scr_ecdf$threshold$alpha, linetype = 2) +
  scale_x_log10() +
  scale_colour_manual(values = c(`FALSE` = "steelblue",
                                 `TRUE` = "firebrick")) +
  labs(x = "Participants per site", y = "Site deviation score",
       colour = "Flagged") +
  theme_minimal()
```

![](ecdf-scoring_files/figure-html/small-sites-1.png)

## Assumptions

- Site scores are comparable across sites. This holds best when all
  sites use one aggregation and have similar sizes; small sites are
  over-flagged.
- The threshold is relative: about a share $`1 - q`$ of sites is
  flagged, even in a trial without anomalies.
- Tuning $`q`$ needs labelled sites and enough of them for
  cross-validation.
- The threshold is in deviation-score units and can be applied to new
  data scored with the same model; see
  [`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md)
  in
  [`vignette("qtldeep-workflow")`](https://impala-consortium.github.io/qtldeep/articles/qtldeep-workflow.md).
