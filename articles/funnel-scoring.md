# Funnel scoring with any prediction model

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

Sites in a clinical trial differ in size. A small site’s average is
noisy, so ranking sites by their average deviation, or flagging them
above a single empirical quantile, over-flags small sites. A funnel plot
fixes this: the standard error of a site mean shrinks with $`\sqrt{n}`$,
so the site mean is turned into a z-score

``` math
z_s = \frac{\bar x_s - \mu}{\sqrt{\phi}\,\sigma / \sqrt{n_s}},
```

where $`\phi`$ absorbs overdispersion across sites. z-scores can be
flagged at fixed cut-offs ($`\pm 2`$, $`\pm 3`$) without
train/validation calibration.

qtldeep scores predictions from **any** model this way:

- the multivariate deviation score per visit (squared, direction-masked
  residuals) gives one site z-score per site, flagged on both sides:
  high means the model fits the site worse than expected, low means
  unusually well (too little variability, copied or imputed values);
- signed residuals per attribute give a z-score per site and attribute,
  so a drill-down can tell under- from over-reporting.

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

![](funnel-scoring_files/figure-html/site-sizes-1.png)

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

Uneven site sizes are exactly where a funnel helps.
[`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
holds the funnel settings; site exposure is the number of visits (the
default), and `funnel(exposure = "patients")` uses participant means
instead.

``` r

scoring <- funnel(exposure = "visits")
```

## 3. LSTM autoencoder

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
fits the LSTM autoencoder and returns the model;
[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
holds its training settings.
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
predicts with it and scores the reconstructions with
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
the hierarchical study prediction scorer. The result is an `hsps_funnel`
object; it holds scores only, not the model.

``` r

# epochs reduced from the default derived from the data to shorten runtime
m <- autoencoder(
  trial, time = "day", attributes = attrs, types = types,
  model = lstm(epochs = 20L, latent_dim = 4L, hidden_dim = 16L),
  seed = 1, verbose = FALSE
)
```

``` r

scr <- score(m, directions = directions, method = scoring)
scr
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 176 | patients: 1299 | visits: 16385 
#>    attribute       type transform residuals
#>          alt     skewed       log        sd
#>          ast     skewed       log        sd
#>          alb continuous      none        sd
#>         n_ae      count      none   poisson
#>   log scale: alt (offset 3), ast (offset 3.5) 
#>   flagged sites: 8 
#>    higher than expected:
#>    - 28 (score 5.196)
#>    - 8 (score 4.774)
#>    - 172 (score 3.087)
#>    - 59 (score 2.917)
#>    - 25 (score 2.825)
#>    - 10 (score 2.536)
#>    - 107 (score 2.356)
#>    - 89 (score 2)
#>   flagged site x attribute combinations: 18 
#>   flagged patients: 43 (43 higher, 0 lower than expected) 
#>   flagged patient x attribute combinations: 163
```

The site funnel plots each site’s mean log deviation score against its
exposure. Limits are wide for small sites and narrow for large ones.
Visit counts per site span more than an order of magnitude, so the
exposure axis is log10 by default (`log_x = "auto"`). All plots go
through [`plot()`](https://rdrr.io/r/graphics/plot.default.html), with
`what` choosing the plot type:

``` r

plot(scr, "site_funnel")
```

![](funnel-scoring_files/figure-html/lstm-site-funnel-1.png)

Per-attribute funnels use the signed residuals; only the side matching
each attribute’s direction is flagged.

``` r

plot(scr, "site_attribute_funnel")
```

![](funnel-scoring_files/figure-html/lstm-attribute-funnel-1.png)

Inspect the ALT-shift site with the highest site z-score. `scr` stores
the signed residuals per visit, so
[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
needs neither data nor predictions:

``` r

top_lab_site <- scr$site_funnel |>
  filter(site_id %in% lab_sites) |>
  slice_max(z, n = 1) |>
  pull(site_id)
inspect(scr, site_id = top_lab_site) |>
  print(top_patients = 3)
#> Inspection of site '8' (hsps)
#>   Site deviation: mean 0.988, exposure 299, z = 4.77, flag +2 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits    z flag
#>        1145      4.40       13 3.13    2
#>        0678      3.79       13 2.65    1
#>        1128      2.53       13 2.11    1
#> 
#> Top attributes (signed funnel z-score; ratio to study mean contribution; share, %):
#>  attribute direction ratio share  metric     z flag
#>        alt two-sided 1.742  27.2  0.4028  5.63    2
#>        ast two-sided 1.849  28.9 -0.4647 -5.14   -2
#>        alb two-sided 1.912  29.9 -0.0636 -1.35    0
#>       n_ae     under 0.894  14.0  0.1896  1.04    0
```

Attribute `ratio` compares the site’s mean contribution with the study
mean, so an attribute the model fits poorly everywhere stays near 1;
`share` expresses the ratios as percentages. Here the ratios of the labs
are 1.7 to 1.9: the site fits worse than average on every lab, but not
on AEs. The signed z-scores show ALT high and AST low: the model
reconstructs the two correlated labs from each other, so the shifted ALT
pulls the AST reconstruction up and leaves AST below its prediction. The
same inspection works for a single participant, listing their visits
with the attribute that deviates most relative to the study:

``` r

top_patient <- scr$patient_funnel |>
  filter(site_id == top_lab_site) |>
  slice_max(z, n = 1) |>
  pull(patient_id)
inspect(scr, patient_id = top_patient)
#> Inspection of patient '1145' at site '8' (hsps)
#>   Patient deviation: mean 1.43, exposure 13, z = 3.13, flag +2 (flagged) 
#> 
#> Top visits:
#>  visit score top_attribute
#>      0 13.05           alb
#>      4  9.15           alb
#>     28  8.56           alb
#>      8  8.01           alb
#>     12  5.54           alb
#> 
#> Top attributes (signed funnel z-score; ratio to study mean contribution; share, %):
#>  attribute direction ratio share metric      z flag
#>        alt two-sided  1.44  11.5  0.521  2.244    1
#>        ast two-sided  1.36  10.9 -0.686 -2.188   -1
#>        alb two-sided  8.26  65.9 -0.361 -1.436    0
#>       n_ae     under  1.47  11.7 -0.291 -0.541    0
```

The same funnel at patient level uses each participant’s visits as
exposure. The site’s participants are highlighted; all other
participants are grey:

``` r

plot(scr, "patient_funnel", site_id = top_lab_site)
```

![](funnel-scoring_files/figure-html/lstm-patient-funnel-1.png)

Per attribute, the same site’s participants stand out on ALT only:

``` r

plot(scr, "patient_attribute_funnel", site_id = top_lab_site)
```

![](funnel-scoring_files/figure-html/lstm-patient-attribute-funnel-1.png)

Trajectories show the shift directly. Each injected site gets a facet
with its participants coloured by their ALT flag, all other participants
in grey and the study mean in gold. Raw values are read from `trial`,
which `scr` references by name and checks for changes (pass `data =`
inside functions or when the name differs):

``` r

plot(scr, "spaghetti", flags_from = "alt", site_id = lab_sites) +
  labs(y = "ALT (U/L)")
#> Warning: Removed 9 rows containing missing values or values outside the scale range
#> (`geom_line()`).
```

![](funnel-scoring_files/figure-html/lstm-spaghetti-1.png)

`show_predicted = TRUE` adds the predictions as dashed lines, passed
with `predictions = predict(m, trial)`. For the LSTM these follow the
observed values closely: an autoencoder sees each value it reconstructs,
so a shift shows up only where it breaks the relation to the other
attributes (here ALT vs AST), not as a visible gap per participant.

AE counts behave differently. The right panel shows the three
under-reporting sites with their AE counts accumulated per participant,
observed (solid) and expected by the LSTM (dashed):

``` r

pred_lstm <- predict(m, trial)
plot(scr, "cumcounts", attribute = "n_ae", site_id = ae_sites,
     predictions = pred_lstm)
```

![](funnel-scoring_files/figure-html/lstm-cumcounts-1.png)

The LSTM is trained on the counts per visit with the Poisson loss and
expects about as many AEs at these sites as in the study (gold), while
their observed counts fall far behind. Two of the sites are flagged low
for AEs; the smallest stays inside the limits.

## 4. Why not a single empirical quantile?

The paper’s scoring aggregates scores to sites and flags sites above an
empirical quantile of all site scores. The spread of site scores is much
larger for small sites, so a fixed quantile mostly catches small sites:

``` r

scr_ecdf <- score(m, directions = directions,
                  method = quantile_threshold(q = 0.95))
q95 <- scr_ecdf$threshold$alpha
scr_ecdf$site_scores |>
  mutate(above_q95 = E_site > q95) |>
  ggplot(aes(n_patients, E_site, colour = above_q95)) +
  geom_point() +
  geom_hline(yintercept = q95, linetype = 2) +
  scale_x_log10() +
  scale_colour_manual(values = c(`FALSE` = "steelblue", `TRUE` = "firebrick")) +
  labs(x = "Participants per site", y = "Site deviation score (mean)",
       colour = "Above 95% quantile") +
  theme_minimal()
```

![](funnel-scoring_files/figure-html/ecdf-bias-1.png)

`method = quantile_threshold()` selects the paper’s empirical quantile
scoring in
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
and
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md);
see
[`vignette("ecdf-scoring")`](https://impala-consortium.github.io/qtldeep/articles/ecdf-scoring.md).

## 5. Bring your own model

[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
takes observed data and predictions from any model, matched by site,
participant and visit. Predictions must be on the observation scale.

### Regression, y ~ X

Each attribute gets its own model from visit, age and sex: linear models
for the labs and a Poisson GLM for the AE count per visit. ALT and AST
are modelled on the log scale and predicted back with
[`exp()`](https://rdrr.io/r/base/Log.html); `types` tells
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
to score them on the log scale as well. The model never sees the value
it predicts, so a site that reports fewer AEs than expected for its
participants leaves a negative residual.

``` r

lab_attrs <- c("alt", "ast", "alb")
lab_formula <- function(a) {
  response <- if (a %in% skewed) paste0("log(", a, ")") else a
  reformulate(c("factor(visit)", "age", "sex"), response)
}
m_labs <- lab_attrs |>
  set_names() |>
  map(\(a) lm(lab_formula(a), data = trial))
m_ae <- glm(n_ae ~ factor(visit) + age + sex, family = poisson,
            data = trial)

pred_glm <- trial |>
  mutate(
    across(all_of(lab_attrs), \(x) predict(m_labs[[cur_column()]], trial)),
    across(all_of(skewed), exp),
    n_ae = predict(m_ae, newdata = trial, type = "response")
  )

scr_glm <- hsps(trial, pred_glm, attributes = attrs, types = types,
                directions = directions, method = scoring)
scr_glm
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 176 | patients: 1299 | visits: 16385 
#>    attribute       type transform residuals
#>          alt     skewed       log        sd
#>          ast     skewed       log        sd
#>          alb continuous      none        sd
#>         n_ae      count      none   poisson
#>   log scale: alt (offset 3), ast (offset 3.5) 
#>   flagged sites: 7 
#>    higher than expected:
#>    - 28 (score 5.488)
#>    - 172 (score 3.082)
#>    - 59 (score 2.827)
#>    - 8 (score 2.758)
#>    - 186 (score 2.747)
#>    - 25 (score 2.224)
#>    - 10 (score 2.115)
#>   flagged site x attribute combinations: 21 
#>   flagged patients: 54 (54 higher, 0 lower than expected) 
#>   flagged patient x attribute combinations: 194
```

``` r

plot(scr_glm, "site_attribute_funnel", log_x = TRUE)
```

![](funnel-scoring_files/figure-html/glm-attribute-funnel-1.png)

Cumulative AE counts, as in
[simaerep](https://openpharma.github.io/simaerep/), show under-reporting
as sites whose observed mean (solid, coloured by site flag) falls behind
their expected count from the model (dashed). The expected count is
close to the study mean (gold), since the sites’ participants are
similar to the study population; the signal is the gap between solid and
dashed. The right panel shows the sites flagged for AEs, with
participants coloured by their own AE flag. `hsps` objects do not keep
predictions, so they are passed for the expected count:

``` r

plot(scr_glm, "cumcounts", attribute = "n_ae", predictions = pred_glm)
```

![](funnel-scoring_files/figure-html/glm-cumcounts-1.png)

### PCA reconstruction

Keeping the first two principal components and projecting back is a
linear autoencoder; it predicts each attribute from the others. ALT and
AST enter on the log scale.

``` r

logged <- trial |>
  select(all_of(attrs)) |>
  mutate(across(all_of(skewed), log))
x <- scale(as.matrix(logged))
# prcomp() needs complete data: fill missing labs with the mean (0).
x[is.na(x)] <- 0
pc <- prcomp(x)
k <- 2
rec <- pc$x[, seq_len(k)] %*% t(pc$rotation[, seq_len(k)])
rec <- sweep(rec, 2, attr(x, "scaled:scale"), `*`)
rec <- sweep(rec, 2, attr(x, "scaled:center"), `+`)
rec[, skewed] <- exp(rec[, skewed])
# A linear reconstruction can be negative; such counts are set to 0 and
# scored by their standardized difference.
rec[, "n_ae"] <- pmax(rec[, "n_ae"], 0)
pred_pca <- trial |>
  select(-all_of(attrs)) |>
  bind_cols(as_tibble(rec))

scr_pca <- hsps(trial, pred_pca, attributes = attrs, types = types,
                residuals = c(n_ae = "sd"), directions = directions,
                method = scoring)
plot(scr_pca, "site_funnel")
```

![](funnel-scoring_files/figure-html/pca-1.png)

## 6. Comparison

For each injected site and model, the table shows two z-scores: the
deviation z-score of the site, from the visit deviation scores over all
attributes, and the z-score of the injected attribute, each followed by
its flag in brackets: $`\pm 1`$ beyond $`\pm 2`$, $`\pm 2`$ beyond
$`\pm 3`$, attribute z-scores only on the side of the attribute’s
direction. Only the attribute z-score tells the direction of the
anomaly. The last output counts the sites without an injected anomaly
that are flagged for ALT or AEs; real trial data has its own unusual
sites.

``` r

scores <- list(lstm = scr, glm = scr_glm, pca = scr_pca)

z_scores <- function(scr, model) {
  deviation_z <- scr$site_funnel |>
    transmute(site_id, deviation_z = sprintf("%.1f (%+d)", z, flag))
  attribute_z <- scr$attribute_scores |>
    transmute(site_id, attribute,
              attribute_z = sprintf("%.1f (%+d)", z, flag))
  truth |>
    left_join(deviation_z, by = "site_id") |>
    left_join(attribute_z, by = c("site_id", "attribute")) |>
    select(deviation_z, attribute_z) |>
    rename_with(\(column) paste(model, column))
}

truth |>
  select(site_id, anomaly) |>
  bind_cols(imap(scores, z_scores)) |>
  knitr::kable()
```

| site_id | anomaly | lstm deviation_z | lstm attribute_z | glm deviation_z | glm attribute_z | pca deviation_z | pca attribute_z |
|:---|:---|:---|:---|:---|:---|:---|:---|
| 104 | ALT shift | 0.3 (+0) | 1.2 (+0) | -0.1 (+0) | 0.8 (+0) | -0.3 (+0) | 1.4 (+0) |
| 8 | ALT shift | 4.8 (+2) | 5.6 (+2) | 2.8 (+1) | 3.0 (+2) | 4.3 (+2) | 5.9 (+2) |
| 172 | ALT shift | 3.1 (+2) | 7.9 (+2) | 3.1 (+2) | 6.7 (+2) | 3.4 (+2) | 6.6 (+2) |
| 62 | AE under-reporting | -1.3 (+0) | -1.7 (+0) | -1.3 (+0) | -1.7 (+0) | -2.0 (-1) | -0.9 (+0) |
| 139 | AE under-reporting | -1.4 (+0) | -2.7 (-1) | -1.1 (+0) | -2.6 (-1) | -1.7 (+0) | -2.1 (-1) |
| 140 | AE under-reporting | -1.9 (+0) | -3.0 (-1) | -1.6 (+0) | -3.0 (-1) | -2.6 (-1) | -1.8 (+0) |

``` r


scores |>
  map_int(\(scr) {
    scr$attribute_scores |>
      filter(attribute %in% truth$attribute, flag != 0L,
             !site_id %in% truth$site_id) |>
      distinct(site_id) |>
      nrow()
  })
#> lstm  glm  pca 
#>    2    3    3
```

What to take from this:

- The **ALT shift** breaks the ALT/AST correlation. The reconstruction
  models (LSTM and PCA) see the mismatch between the two labs, so the
  anomaly shows up in the site deviation score and in the attribute
  z-scores. A small injected site can stay inside the limits: the funnel
  asks for more evidence from sites with few participants.
- **AE under-reporting** is a level shift of one attribute. The
  regression model predicts AEs without seeing them, so the residual is
  negative. The LSTM, trained with the Poisson loss, expects about the
  study level as well and gives similar AE z-scores. PCA partly
  reconstructs each participant’s own low counts, so its AE z-scores are
  weaker. Wide variation in AE counts between sites keeps all z-scores
  moderate; more visits per site (longer follow-up) helps.
- The scoring, funnels, flags and drill-down are the same for every
  model; only the predictions differ.

## Assumptions

- Flags are per site and per attribute, without multiplicity adjustment.
- $`\phi`$ is estimated from all sites, including anomalous ones, as in
  `{gsm}`; strong anomalies inflate it slightly and shrink all z-scores.
- Deviation scores are right-skewed and are `log1p`-transformed before
  the funnel; the normal approximation is weakest for very small sites.
  \`\`\`
