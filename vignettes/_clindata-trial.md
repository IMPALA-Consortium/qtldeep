## 1. Data: clindata

`clindata` holds anonymized trial data in the gsm "rawplus" format: 1,301
participants at 176 sites. We use three labs (ALT, AST, albumin) and the
cumulative number of treatment-emergent adverse events (AEs) per
participant, from baseline to week 48, where visits are every 4 weeks.

```{r data}
week_of <- function(x) {
  case_when(
    x %in% c("Baseline/Day 1", "Day 1") ~ 0,
    grepl("^Week ", x) ~ suppressWarnings(as.numeric(sub("^Week ", "", x))),
    .default = NA_real_
  )
}
# LSTM runtime grows with sequence length; later visits are 8-weekly.
weeks <- seq(0, 48, by = 4)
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
attrs <- c("alt", "ast", "alb", "cum_ae")
# Data types set how attributes are transformed, trained and scored; ALT and
# AST are positive and skewed and handled on the log scale.
types <- c(alt = "skewed", ast = "skewed", cum_ae = "cumulative_count")
skewed <- c("alt", "ast")
glimpse(trial)
```

Site sizes are very uneven, from a handful of participants to dozens:

```{r site-sizes}
site_sizes <- trial |>
  distinct(site_id, subject_id) |>
  count(site_id, name = "n_patients")
summary(site_sizes$n_patients)
ggplot(site_sizes, aes(n_patients)) +
  geom_histogram(binwidth = 2) +
  labs(x = "Participants per site", y = "Sites") +
  theme_minimal()
```

## 2. Inject known anomalies

We add two kinds of site-level anomalies, so we know what should be found:

* **ALT shift:** ALT doubles at three sites. AST is left alone, so the usual
  ALT/AST correlation breaks.
* **AE under-reporting:** three larger sites report only 10% of their AEs.

ALT and AST are declared positive and skewed in `types`, so models and
scores use them on the log scale, where doubling is a shift of +0.69 at any
ALT level. AEs are counted per visit, under-reported, and then given to the
models as cumulative counts per participant (`cum_ae`, type
`"cumulative_count"`).

```{r inject}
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
  ) |>
  arrange(subject_id, day) |>
  mutate(cum_ae = cumsum(n_ae), .by = subject_id) |>
  select(-n_ae)

truth <- tibble(
  site_id = c(lab_sites, ae_sites),
  anomaly = rep(c("ALT shift", "AE under-reporting"), each = 3),
  attribute = rep(c("alt", "cum_ae"), each = 3)
) |>
  left_join(site_sizes, by = "site_id")
truth
```

AEs are a reporting risk only on the low side, so the AE attribute gets
`direction = "under"`; labs are two-sided.

```{r directions}
directions <- c("two-sided", "two-sided", "two-sided", "under")
```
