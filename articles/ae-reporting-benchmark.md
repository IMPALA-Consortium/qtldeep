# Detecting AE under- and over-reporting: method comparison

> This vignette needs the `clindata` package
> (`pak::pak("Gilead-BioStats/clindata")`), simaerep, gsm.core, dplyr,
> tidyr, purrr, furrr, future and the torch backend
> ([`torch::install_torch()`](https://torch.mlverse.org/docs/reference/install_torch.html));
> code is shown but not run.

``` r

library(qtldeep)
library(dplyr)
library(tidyr)
library(purrr)
library(furrr)
library(ggplot2)
```

This vignette compares six methods for detecting sites that report too
few or too many adverse events (AEs). It first shows what every method
sees in the unmodified data, then how often each detects injected under-
and over-reporting. Every method flags with the fixed limit it would use
in practice.

This vignette uses all scheduled visits up to week 144: every 4 weeks up
to week 48, every 8 weeks up to week 96 and every 12 weeks after that.

``` r

weeks <- c(seq(0, 48, by = 4), seq(56, 96, by = 8), seq(108, 144, by = 12))
```

The mean number of AEs per visit, and per 4 weeks since the previous
visit, with the number of participants at each visit. AEs counted at a
visit are those since the previous visit, so longer intervals collect
more AEs; the study mean predicts each visit separately and accounts for
this:

``` r

ae_per_visit <- trial |>
  arrange(subject_id, day) |>
  mutate(interval_days = day - lag(day), .by = subject_id) |>
  mutate(ae_per_4_weeks = if_else(interval_days > 0,
                                  n_ae / interval_days * 28, NA)) |>
  summarise(
    `per visit` = mean(n_ae),
    `per 4 weeks` = mean(ae_per_4_weeks, na.rm = TRUE),
    participants = n(),
    .by = visit
  ) |>
  pivot_longer(c(`per visit`, `per 4 weeks`), names_to = "scale",
               values_to = "mean_ae")

ggplot(ae_per_visit, aes(visit, mean_ae, colour = scale)) +
  geom_line() +
  geom_point(aes(size = participants)) +
  scale_size_area(max_size = 3) +
  labs(x = "Week", y = "Mean AEs", colour = NULL, size = "Participants") +
  theme_minimal() +
  theme(legend.position = "bottom")
```

## 2. Methods

| Method | Site score | Flag |
|----|----|----|
| LSTM | funnel z-score against an LSTM autoencoder | z of at most -2 or at least 2 (limits -3, -2, 2, 3) |
| feed-forward | funnel z-score against a feed-forward autoencoder | z of at most -2 or at least 2 (limits -3, -2, 2, 3) |
| study mean | funnel z-score against the study mean at each visit | z of at most -2 or at least 2 (limits -3, -2, 2, 3) |
| simaerep | `event_prob` from resampled sites, corrected for multiple sites | at most -0.99 or at least 0.99 |
| classical funnel | AEs per visit, normal approximation with overdispersion (gsm) | z of at most -2 or at least 2 |
| aerate-boxplot | AEs per visit | below or above the boxplot whiskers |

The first three score the raw AE count per visit with
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md);
the autoencoders are trained with the Poisson loss on the AE counts
together with ALT, AST and albumin. simaerep gets the cumulative AE
count per participant and runs with `inframe = TRUE`; its probability is
corrected for testing many sites (`mult_corr = TRUE`, the default). The
classical funnel is the gsm rate analysis: the AE rate per visit of each
site against the study rate, with the z-score corrected for
overdispersion. The aerate-boxplot takes the AE rate per visit of all
sites and flags those beyond the whiskers, 1.5 interquartile ranges from
the quartiles.

Every method also gives a continuous site score, larger for more AEs:
the z-score, `event_prob`, the gsm score or the AE rate per visit. The
area under the curve (AUC) of these scores measures detection without a
limit.

**Sites.** All sites are evaluated, as in practice, including small
sites and sites such as 43 that report unusually many AEs without any
change. The sites with anomalies are drawn from the sites with at least
10 participants; in a smaller site even a complete loss of AEs is hardly
visible.

``` r

directions <- c("two-sided", "two-sided", "two-sided", "two-sided")
funnel_settings <- funnel(thresholds = c(-3, -2, 2, 3))
evaluated <- site_sizes |>
  pull(site_id)
large_sites <- site_sizes |>
  filter(n_patients >= 10) |>
  pull(site_id)
methods <- c("LSTM", "feed-forward", "study mean", "simaerep",
             "classical funnel", "aerate-boxplot")
m_settings <- list(
  LSTM = lstm(latent_dim = 4L, hidden_dim = 16L, epochs = ae_epochs),
  `feed-forward` = feedforward(latent_dim = 2L, hidden = c(16L, 8L),
                               epochs = ae_epochs)
)
```

``` r

z_flags <- function(scr) {
  scr$attribute_scores |>
    filter(attribute == "n_ae", site_id %in% evaluated) |>
    transmute(site_id, score = z, flagged_low = flag < 0L,
              flagged_high = flag > 0L)
}

fit_autoencoder <- function(data, model, seed) {
  autoencoder(data, time = "day", attributes = attrs, types = types,
              model = model, seed = seed, verbose = FALSE)
}

study_mean_predictions <- function(data) {
  data |>
    mutate(n_ae = mean(n_ae), .by = visit)
}

score_study_mean <- function(data) {
  hsps(data, study_mean_predictions(data), attributes = "n_ae",
       types = c(n_ae = "count"), directions = "two-sided",
       method = funnel_settings)
}

visit_counts <- function(data) {
  data |>
    arrange(subject_id, day) |>
    mutate(visit = row_number(), n_event = cumsum(n_ae), .by = subject_id) |>
    transmute(study_id = "clindata", site_id, patient_id = subject_id,
              visit, n_event)
}

run_simaerep <- function(df_visit) {
  withCallingHandlers(
    simaerep::simaerep(df_visit, under_only = FALSE, inframe = TRUE,
                       progress = FALSE),
    warning = \(w) {
      if (grepl("implicitly missing visit", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

simaerep_flags <- function(evrep) {
  evrep$df_eval |>
    collect() |>
    filter(site_id %in% evaluated) |>
    transmute(site_id, score = event_prob,
              flagged_low = event_prob <= -0.99,
              flagged_high = event_prob >= 0.99)
}

classical_funnel <- function(data) {
  subject_counts <- data |>
    summarise(Numerator = sum(n_ae), Denominator = n(),
              .by = c(subject_id, site_id)) |>
    transmute(SubjectID = subject_id, GroupID = site_id, GroupLevel = "Site",
              Numerator, Denominator)
  gsm.core::Transform_Rate(subject_counts)
}

funnel_scores <- function(transformed) {
  suppressMessages(gsm.core::Analyze_NormalApprox(transformed,
                                                  strType = "rate"))
}

funnel_flags <- function(analyzed) {
  analyzed |>
    filter(GroupID %in% evaluated) |>
    transmute(site_id = GroupID, score = Score, flagged_low = Score <= -2,
              flagged_high = Score >= 2)
}

site_rates <- function(data) {
  rates <- data |>
    filter(site_id %in% evaluated) |>
    summarise(rate = sum(n_ae) / n(), .by = site_id)
  # Quartiles as in ggplot2::geom_boxplot(), so flags match the plot.
  quartiles <- quantile(pull(rates, rate), c(0.25, 0.75))
  iqr <- quartiles[[2]] - quartiles[[1]]
  rates |>
    mutate(flagged_low = rate < quartiles[[1]] - 1.5 * iqr,
           flagged_high = rate > quartiles[[2]] + 1.5 * iqr)
}

all_flags <- function(data, seed) {
  trained <- imap(m_settings, \(model, method) {
    m <- fit_autoencoder(data, model, seed)
    z_flags(score(m, data = data, directions = directions,
                  method = funnel_settings)) |>
      mutate(method = method)
  }) |>
    bind_rows()
  bind_rows(
    trained,
    z_flags(score_study_mean(data)) |> mutate(method = "study mean"),
    simaerep_flags(run_simaerep(visit_counts(data))) |>
      mutate(method = "simaerep"),
    funnel_flags(funnel_scores(classical_funnel(data))) |>
      mutate(method = "classical funnel"),
    site_rates(data) |>
      select(site_id, score = rate, flagged_low, flagged_high) |>
      mutate(method = "aerate-boxplot")
  )
}
```

## 3. The unmodified data

Each method on clindata as it is, without injected anomalies.

### LSTM

The cumulative AE counts per participant, observed (solid) and expected
by the model (dashed), for the sites with the largest z-scores:

``` r

m_lstm <- fit_autoencoder(trial, m_settings$LSTM, seed = 1)
scr_lstm <- score(m_lstm, data = trial, directions = directions,
                  method = funnel_settings)
plot(scr_lstm, "cumcounts", attribute = "n_ae",
     predictions = predict(m_lstm, trial))
```

### Feed-forward

``` r

m_feedforward <- fit_autoencoder(trial, m_settings$`feed-forward`, seed = 1)
scr_feedforward <- score(m_feedforward, data = trial, directions = directions,
                         method = funnel_settings)
plot(scr_feedforward, "cumcounts", attribute = "n_ae",
     predictions = predict(m_feedforward, trial))
```

### Study mean

``` r

pred_study_mean <- study_mean_predictions(trial)
scr_study_mean <- hsps(trial, pred_study_mean, attributes = "n_ae",
                       types = c(n_ae = "count"), directions = "two-sided",
                       method = funnel_settings)
plot(scr_study_mean, "cumcounts", attribute = "n_ae",
     predictions = pred_study_mean)
```

### simaerep

simaerep draws the same kind of plot: the cumulative AEs per participant
of a site against the study, with the probability of under- or
over-reporting per site:

``` r

df_visit <- visit_counts(trial)
evrep <- run_simaerep(df_visit)
plot(evrep, study = "clindata", df_visit = df_visit)
```

### Classical funnel

The AE rate per visit of every site against its number of visits, with
the study rate (dotted) and the limits at z = ±2 (dashed) and ±3
(solid):

``` r

transformed <- classical_funnel(trial)
funnel_limits <- suppressMessages(
  gsm.core::Analyze_NormalApprox_PredictBounds(
    transformed, vThreshold = c(-3, -2, 2, 3), strType = "rate"
  )
) |>
  mutate(limit = case_when(Threshold == 0 ~ "study rate",
                           abs(Threshold) == 2 ~ "±2",
                           .default = "±3"))
funnel_sites <- funnel_scores(transformed) |>
  mutate(flag = case_when(Score <= -2 ~ "low", Score >= 2 ~ "high",
                          .default = "none"))

ggplot(funnel_sites, aes(Denominator, Metric)) +
  geom_line(data = funnel_limits,
            aes(group = Threshold, linetype = limit), colour = "grey40") +
  geom_point(aes(colour = flag)) +
  scale_x_log10() +
  scale_colour_manual(values = c(low = "firebrick", high = "darkorange",
                                 none = "steelblue")) +
  scale_linetype_manual(values = c(`study rate` = "dotted", `±2` = "dashed",
                                   `±3` = "solid")) +
  labs(x = "Visits per site", y = "AEs per visit", colour = "Flag",
       linetype = "Limit") +
  theme_minimal()
```

### aerate-boxplot

The AE rate per visit of all sites:

``` r

box_sites <- site_rates(trial) |>
  mutate(flag = case_when(flagged_low ~ "low", flagged_high ~ "high",
                          .default = "none"))

ggplot(box_sites, aes(x = "", y = rate)) +
  geom_boxplot(outlier.shape = NA, width = 0.4) +
  geom_jitter(aes(colour = flag), width = 0.1, height = 0) +
  scale_colour_manual(values = c(low = "firebrick", high = "darkorange",
                                 none = "steelblue")) +
  labs(x = NULL, y = "AEs per visit", colour = "Flag") +
  theme_minimal()
```

### Flagged sites

The sites flagged by at least one method in the unmodified data:

``` r

unmodified_flags <- bind_rows(
  z_flags(scr_lstm) |> mutate(method = "LSTM"),
  z_flags(scr_feedforward) |> mutate(method = "feed-forward"),
  z_flags(scr_study_mean) |> mutate(method = "study mean"),
  simaerep_flags(evrep) |> mutate(method = "simaerep"),
  funnel_flags(funnel_scores(transformed)) |>
    mutate(method = "classical funnel"),
  box_sites |>
    select(site_id, flagged_low, flagged_high) |>
    mutate(method = "aerate-boxplot")
)

unmodified_flags |>
  mutate(flag = case_when(flagged_low ~ "low", flagged_high ~ "high",
                          .default = "")) |>
  select(site_id, method, flag) |>
  pivot_wider(names_from = method, values_from = flag) |>
  filter(if_any(-site_id, \(flag) flag != "")) |>
  left_join(site_sizes, by = "site_id") |>
  relocate(n_patients, .after = site_id) |>
  arrange(desc(n_patients)) |>
  knitr::kable()
```

## 4. Experiment

**Scenarios.** In every repetition, 6 sites with at least 10
participants are changed:

- **under-reporting:** 25%, 50%, 75% or 100% of their AEs are missing,
  each AE kept with probability 75%, 50%, 25% or 0;
- **over-reporting:** they report 150%, 200% or 300% of their AEs; extra
  AEs are added at every visit, a Poisson number with a mean of the
  excess times the study’s AE rate at that visit, e.g. half the study
  rate for 150%.

Each scenario is a new data set, always with the same 6 sites, and the
models are trained again on it.

**Detection.** The true positive rate (TPR) is the share of the 6 sites
flagged in the direction of the anomaly: low for under-reporting, high
for over-reporting. The false positive rate (FPR) is the share of the
other sites flagged in the same direction, among all other sites, as in
practice, and among the other sites with at least 10 participants, the
sites the 6 are drawn from. Small sites are rarely flagged, so the FPR
among all sites is lower than among large ones; only the latter compares
with the TPR. The AUC compares the 6 sites with all other sites.

**Parallel runs.** Every repetition and scenario is one task, run in
parallel with furrr. Each task writes its results to a file in
`results_dir`; the number of files shows the progress.

``` r

n_anomalous <- 6L
reported_shares <- c(0, 0.25, 0.5, 0.75, 1.5, 2, 3)

workers <- as.integer(params$workers)
if (workers < 1L) workers <- max(1L, future::availableCores(omit = 1L))
# Torch threads are shared out so the workers do not compete for cores.
torch_threads <- max(1L, future::availableCores() %/% workers)

change_reporting <- function(data, sites, reported, seed) {
  # furrr sets another RNG kind; reset it so the changes are reproducible.
  set.seed(seed, kind = "Mersenne-Twister")
  data |>
    mutate(study_rate = mean(n_ae), .by = visit) |>
    mutate(n_ae = case_when(
      !site_id %in% sites ~ n_ae,
      reported < 1 ~ rbinom(n(), n_ae, reported),
      reported > 1 ~ n_ae + rpois(n(), (reported - 1) * study_rate),
      .default = n_ae
    )) |>
    select(-study_rate)
}

run_task <- function(repetition, reported, selected_sites, task_file) {
  if (file.exists(task_file)) return(readRDS(task_file))
  torch::torch_set_num_threads(torch_threads)
  data <- change_reporting(trial, selected_sites, reported,
                           seed = 1000 * repetition + round(100 * reported))
  task_results <- all_flags(data, seed = repetition) |>
    mutate(selected = site_id %in% selected_sites, repetition, reported)
  saveRDS(task_results, task_file)
  task_results
}
```

## 5. Run

The 6 sites of a repetition are drawn before the tasks start, so all
scenarios of a repetition use the same sites.

``` r

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
message("results are written to ", results_dir)

selected <- tibble(repetition = seq_len(repetitions)) |>
  mutate(selected_sites = map(repetition, \(repetition) {
    set.seed(repetition, kind = "Mersenne-Twister")
    sample(large_sites, n_anomalous)
  }))

tasks <- selected |>
  cross_join(tibble(reported = reported_shares)) |>
  mutate(task_file = file.path(
    results_dir,
    sprintf("repetition%02d-reported%03d.rds", repetition,
            round(100 * reported))
  ))

future::plan(future::multisession, workers = workers)
results <- future_pmap(
  tasks, run_task,
  .options = furrr_options(seed = TRUE, scheduling = Inf,
                           packages = c("qtldeep", "dplyr", "purrr",
                                        "simaerep", "gsm.core"))
) |>
  bind_rows() |>
  mutate(method = factor(method, levels = methods))
future::plan(future::sequential)
```

## 6. Results

``` r

interval <- function(x, n, side) {
  tryCatch(prop.test(x, n)$conf.int[side], error = \(e) NA_real_)
}

summarise_rates <- function(rows, flag) {
  rows |>
    summarise(sites = n(), n_flagged = sum({{ flag }}),
              .by = c(any_of("pool"), method, strength)) |>
    mutate(
      rate = n_flagged / sites,
      low = map2_dbl(n_flagged, sites, interval, side = 1L),
      high = map2_dbl(n_flagged, sites, interval, side = 2L)
    )
}

plot_rate <- function(rates, x_label, y_label) {
  rates |>
    ggplot(aes(factor(strength), rate, colour = method, group = method)) +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0.15,
                  position = position_dodge(0.5), alpha = 0.6) +
    geom_point(position = position_dodge(0.5)) +
    geom_line(position = position_dodge(0.5)) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(x = x_label, y = y_label, colour = NULL) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

rate_table <- function(rates, prefix) {
  rates |>
    arrange(strength) |>
    mutate(cell = sprintf("%.2f (%.2f-%.2f)", rate, low, high)) |>
    select(any_of("pool"), method, strength, cell) |>
    pivot_wider(names_from = strength, values_from = cell,
                names_prefix = prefix) |>
    arrange(across(any_of("pool")), method) |>
    knitr::kable()
}

# The FPR among all other sites and among other sites the 6 could come from.
fpr_by_pool <- function(rows, flag) {
  other <- rows |>
    filter(!selected)
  bind_rows(
    other |>
      mutate(pool = "all sites"),
    other |>
      filter(site_id %in% large_sites) |>
      mutate(pool = "sites with at least 10 participants")
  ) |>
    summarise_rates({{ flag }})
}

under <- results |>
  filter(reported < 1) |>
  mutate(strength = (1 - reported) * 100)
over <- results |>
  filter(reported > 1) |>
  mutate(strength = reported * 100)

under_tpr <- under |>
  filter(selected) |>
  summarise_rates(flagged_low)
under_fpr <- fpr_by_pool(under, flagged_low)
over_tpr <- over |>
  filter(selected) |>
  summarise_rates(flagged_high)
over_fpr <- fpr_by_pool(over, flagged_high)

# Share of pairs of a selected and another site ranked correctly; ties count half.
auc <- function(score, positive) {
  ranks <- rank(score)
  n_positive <- sum(positive)
  n_negative <- sum(!positive)
  (sum(ranks[positive]) - n_positive * (n_positive + 1) / 2) /
    (n_positive * n_negative)
}

summarise_auc <- function(rows, sign) {
  rows |>
    summarise(auc = auc(sign * score, selected),
              .by = c(method, strength, repetition)) |>
    summarise(
      repetitions = n(),
      sd_auc = sd(auc),
      auc = mean(auc),
      .by = c(method, strength)
    ) |>
    mutate(
      low = pmax(0, auc - qt(0.975, repetitions - 1) * sd_auc /
                   sqrt(repetitions)),
      high = pmin(1, auc + qt(0.975, repetitions - 1) * sd_auc /
                    sqrt(repetitions))
    )
}

plot_auc <- function(aucs, x_label) {
  aucs |>
    ggplot(aes(factor(strength), auc, colour = method, group = method)) +
    geom_hline(yintercept = 0.5, linetype = "dotted", colour = "grey40") +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0.15,
                  position = position_dodge(0.5), alpha = 0.6) +
    geom_point(position = position_dodge(0.5)) +
    geom_line(position = position_dodge(0.5)) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(x = x_label, y = "AUC", colour = NULL) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

auc_table <- function(aucs, prefix) {
  aucs |>
    arrange(strength) |>
    mutate(cell = sprintf("%.2f (%.2f-%.2f)", auc, low, high)) |>
    select(method, strength, cell) |>
    pivot_wider(names_from = strength, values_from = cell,
                names_prefix = prefix) |>
    arrange(method) |>
    knitr::kable()
}

# Fewer AEs rank higher for under-reporting.
under_auc <- summarise_auc(under, sign = -1)
over_auc <- summarise_auc(over, sign = 1)
```

### Under-reporting

The TPR, with the 95% interval of the proportion; every point has
`repetitions * 6` sites:

``` r

plot_rate(under_tpr, "AEs missing (%)", "True positive rate")
rate_table(under_tpr, "missing ")
```

The FPR, sites flagged low among the other sites, all and large:

``` r

plot_rate(under_fpr, "AEs missing (%)", "False positive rate") +
  facet_wrap(vars(pool), ncol = 1)
rate_table(under_fpr, "missing ")
```

The AUC: the chance that one of the 6 sites has fewer AEs by the site
score than one of the other sites, the mean over repetitions with its
95% interval:

``` r

plot_auc(under_auc, "AEs missing (%)")
auc_table(under_auc, "missing ")
```

### Over-reporting

The TPR:

``` r

plot_rate(over_tpr, "AEs reported (% of actual)", "True positive rate")
rate_table(over_tpr, "reported ")
```

The FPR, sites flagged high among the other sites, all and large:

``` r

plot_rate(over_fpr, "AEs reported (% of actual)", "False positive rate") +
  facet_wrap(vars(pool), ncol = 1)
rate_table(over_fpr, "reported ")
```

The AUC, the chance that one of the 6 sites has more AEs by the site
score than one of the other sites:

``` r

plot_auc(over_auc, "AEs reported (% of actual)")
auc_table(over_auc, "reported ")
```
