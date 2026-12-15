## 1. Data: clindata

`clindata` holds anonymized trial data in the gsm "rawplus" format: 1,301
participants at 176 sites. We use three labs (ALT, AST, albumin) and the
number of treatment-emergent adverse events (AEs) between scheduled visits,
by default from baseline to week 48, where visits are every 4 weeks.

```{r data}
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
