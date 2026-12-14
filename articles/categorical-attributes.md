# Binary, nominal and ordinal attributes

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
```

Trial data are not only numbers. An adverse event grade, whether a dose
was reduced or how a visit took place are categories. qtldeep models and
scores them next to numeric attributes. You only store them with the
right column type; nothing has to be encoded:

| Column | Kind | Modelled as | Scored as |
|----|----|----|----|
| numeric | continuous (or skewed, count, cumulative count; see `types`) | value | residual |
| logical, or factor/character with 2 levels | binary | probability of the second level (`TRUE`) | observed 0/1 minus probability |
| factor/character with more levels | nominal | probability per level | one residual per level, pooled into one contribution |
| ordered factor | ordinal | rank 1 to k | rank minus predicted rank |

Numeric codes of categories, e.g. 1 = clinic, 2 = remote, are numbers to
R. Convert them to factors first, ordered when the levels have an order.

## 1. A trial with categorical attributes

[`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md)
gives three continuous attributes and a cumulative count. Sites in a
real trial differ in size, so we keep between 3 and 30 participants per
site, and participants leave the study after 4 to 8 visits. We add three
categorical attributes per visit:

- `grade`: the adverse event grade, an ordered factor from `none` to
  `severe`. It rises with `cont1`, so a model can learn it from the
  other attributes.
- `dose_reduced`: a logical; doses are reduced more often at higher
  grades.
- `visit_mode`: how the visit took place, `clinic`, `remote` or `phone`,
  a nominal factor. Remote visits become more common later in the study.

``` r

sim <- simulate_trial(n_sites = 30, subjects_per_site = 30, n_visits = 8,
                      p_cont = 3, p_count = 1, p_binary = 0,
                      anomaly = "none", seed = 7)
set.seed(7)
site_sizes <- tibble(
  site_id = unique(sim$data$site_id),
  n_subjects = sample(3:30, length(site_id), replace = TRUE)
)
subjects <- sim$data |>
  distinct(site_id, subject_id) |>
  left_join(site_sizes, by = "site_id") |>
  filter(row_number() <= n_subjects, .by = site_id) |>
  mutate(last_visit = sample(4:8, n(), replace = TRUE)) |>
  select(subject_id, last_visit)

grade_levels <- c("none", "mild", "moderate", "severe")
trial <- sim$data |>
  inner_join(subjects, by = "subject_id") |>
  filter(visit <= last_visit) |>
  select(-last_visit) |>
  mutate(
    grade = cut(cont1 + rnorm(n(), sd = 0.5), c(-Inf, 0.5, 1.5, 2.5, Inf),
                labels = grade_levels, ordered_result = TRUE),
    dose_reduced = runif(n()) < plogis(-4 + 1.5 * as.integer(grade)),
    mode_draw = runif(n()),
    visit_mode = case_when(
      mode_draw < 0.05 ~ "phone",
      mode_draw < 0.05 + 0.04 * visit ~ "remote",
      .default = "clinic"
    ),
    visit_mode = factor(visit_mode, levels = c("clinic", "remote", "phone"))
  ) |>
  select(-mode_draw)

trial |>
  select(grade, dose_reduced, visit_mode) |>
  summary()
#>       grade      dose_reduced     visit_mode  
#>  none    :2050   Mode :logical   clinic:2600  
#>  mild    : 762   FALSE:2591      remote: 472  
#>  moderate: 345   TRUE :653       phone : 172  
#>  severe  :  87
```

## 2. Inject known anomalies

Three sites each misreport one categorical attribute:

- `S004` grades every adverse event one level too low (under-grading);
- `S011` records 60% of its visits as phone visits;
- `S020` never records a dose reduction.

``` r

grade_site <- "S004"
mode_site <- "S011"
dose_site <- "S020"

trial <- trial |>
  mutate(
    grade_rank = as.integer(grade),
    grade_rank = if_else(site_id == grade_site, pmax(1L, grade_rank - 1L),
                         grade_rank),
    grade = factor(grade_levels[grade_rank], levels = grade_levels,
                   ordered = TRUE),
    visit_mode = if_else(site_id == mode_site & runif(n()) < 0.6,
                         factor("phone", levels = levels(visit_mode)),
                         visit_mode),
    dose_reduced = if_else(site_id == dose_site, FALSE, dose_reduced)
  ) |>
  select(-grade_rank)
```

Under-grading and missing dose reductions are risks on the low side, so
`grade` and `dose_reduced` get the direction `"under"`, like the
cumulative count. Nominal attributes have no low or high side and are
always scored two-sided.

``` r

attrs <- c("cont1", "cont2", "cont3", "count1", "grade", "dose_reduced",
           "visit_mode")
directions <- c("two-sided", "two-sided", "two-sided", "under", "under",
                "under", "two-sided")
```

## 3. Fit the autoencoder

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
derives the kind of every categorical attribute from its column; the
data type of numeric attributes is given in `types`, here `count1` as a
cumulative count. Each type sets how the attribute is transformed,
trained and scored.
[`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md)
shows the result before fitting: Huber for numeric and ordinal
attributes, the binary cross-entropy for `dose_reduced` and the
cross-entropy over the levels for `visit_mode`.

``` r

types <- c(count1 = "cumulative_count")
attribute_settings(trial, attrs, types = types)
#>      attribute             type transform          loss residuals overridden
#> 1        cont1       continuous      none         huber        sd           
#> 2        cont2       continuous      none         huber        sd           
#> 3        cont3       continuous      none         huber        sd           
#> 4       count1 cumulative_count      none         huber        sd           
#> 5        grade          ordinal      rank         huber        sd           
#> 6 dose_reduced           binary indicator           bce     brier           
#> 7   visit_mode          nominal indicator cross_entropy     brier
```

``` r

# epochs reduced from the default derived from the data to shorten runtime
m <- autoencoder(trial, time = "day", attributes = attrs, types = types,
                 model = lstm(epochs = 30L, latent_dim = 4L,
                              hidden_dim = 16L),
                 seed = 1, verbose = FALSE)
```

The printed model shows the same settings:

``` r

m
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 30 | batch size 18 (derived) 
#>   regularization: weight decay 1e-04 | held out 52 participants | best epoch 28 of max 30 | refit 
#>       attribute             type transform          loss residuals
#>           cont1       continuous      none         huber        sd
#>           cont2       continuous      none         huber        sd
#>           cont3       continuous      none         huber        sd
#>          count1 cumulative_count      none         huber        sd
#>           grade          ordinal      rank         huber        sd
#>    dose_reduced           binary indicator           bce     brier
#>      visit_mode          nominal indicator cross_entropy     brier
#>   data: Reference to `trial` (3244 rows, 11 columns)
```

Predictions are on the data scale. `grade` gets a predicted rank between
1 (`none`) and 4 (`severe`), `dose_reduced` the probability of `TRUE`,
and `visit_mode` its most likely level followed by one probability
column per level:

``` r

pred <- predict(m, trial)
pred |>
  select(subject_id, visit, grade, dose_reduced, starts_with("visit_mode")) |>
  head()
#>   subject_id visit     grade dose_reduced visit_mode visit_mode_clinic
#> 1   S001-001     1 0.8507208   0.04623353     clinic         0.8141055
#> 2   S001-001     2 0.8537895   0.04615604     clinic         0.8069804
#> 3   S001-001     3 0.8571696   0.04604814     clinic         0.7909698
#> 4   S001-001     4 0.8685434   0.04782043     clinic         0.7567357
#> 5   S001-001     5 0.8849406   0.05532453     clinic         0.7076586
#> 6   S001-001     6 0.8935744   0.07334328     clinic         0.6619327
#>   visit_mode_remote visit_mode_phone
#> 1         0.1032310       0.08266358
#> 2         0.1159780       0.07704158
#> 3         0.1378519       0.07117834
#> 4         0.1771045       0.06615980
#> 5         0.2312675       0.06107383
#> 6         0.2804962       0.05757116
```

## 4. Score

[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
predicts and scores in one step. A nominal attribute gets one signed
residual per level: the indicator of the observed level minus its
predicted probability. Its contribution to the visit deviation score is
half the sum of its squared level residuals (half the Brier score), so
it counts as one attribute however many levels it has; with two levels
this equals the score of a binary attribute.

``` r

scr <- score(m, directions = directions)
#> Warning: 18 predictions of `count1` below 0 were set to 0.
scr
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 30 | patients: 542 | visits: 3244 
#>       attribute             type transform residuals
#>           cont1       continuous      none        sd
#>           cont2       continuous      none        sd
#>           cont3       continuous      none        sd
#>          count1 cumulative_count      none        sd
#>           grade          ordinal      rank        sd
#>    dose_reduced           binary indicator     brier
#>      visit_mode          nominal indicator     brier
#>   flagged sites: 1 
#>    higher than expected:
#>    - S011 (score 4.298)
#>   flagged site x attribute combinations: 10 
#>   flagged patients: 21 (16 higher, 5 lower than expected) 
#>   flagged patient x attribute combinations: 169
```

The site funnel shows each site’s mean visit deviation score against its
number of visits. Small sites need a larger deviation to be flagged:

``` r

plot(scr, "site_funnel")
```

![](categorical-attributes_files/figure-html/site-funnel-1.png)

Only `S011` stands out overall. The other two injected sites deviate on
a single attribute, which barely moves their overall score; the
attribute scores find them. They have one row per site and attribute,
and per level for `visit_mode`. For the three injected sites:

``` r

injected <- tibble(
  site_id = c(grade_site, mode_site, dose_site),
  attribute = c("grade", "visit_mode", "dose_reduced")
)
scr$attribute_scores |>
  semi_join(injected, by = c("site_id", "attribute")) |>
  select(site_id, attribute, level, direction, metric, z, flag)
#>   site_id    attribute  level direction     metric          z flag
#> 1    S004        grade   <NA>     under -0.1499268 -2.1702131   -1
#> 2    S020 dose_reduced   <NA>     under -0.4233513 -3.4644574   -2
#> 3    S011   visit_mode clinic two-sided -1.5149682 -4.6420716   -2
#> 4    S011   visit_mode remote two-sided -0.1550319 -0.8677956    0
#> 5    S011   visit_mode  phone two-sided  2.8116191  5.1242801    2
```

All three are flagged on the injected side: `S004` low on `grade`,
`S020` low on `dose_reduced`, and `S011` high on `phone` and low on
`clinic`.

The attribute funnel of `visit_mode` has one panel per level, so it
shows which level a site over- or under-reports:

``` r

plot(scr, "site_attribute_funnel", attributes = "visit_mode")
```

![](categorical-attributes_files/figure-html/mode-funnel-1.png)

Binary and ordinal attributes have one funnel each. Only the low side is
flagged, following their direction:

``` r

plot(scr, "site_attribute_funnel", attributes = c("grade", "dose_reduced"))
```

![](categorical-attributes_files/figure-html/grade-dose-funnel-1.png)

## 5. Inspect a site

[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
shows a nominal attribute at its most extreme level:

``` r

inspect(scr, site_id = mode_site)
#> Inspection of site 'S011' (hsps)
#>   Site deviation: mean 2.15, exposure 30, z = 4.30, flag +2 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits    z flag
#>    S011-004     10.71        5 3.69    2
#>    S011-005      9.87        7 3.59    2
#>    S011-003      7.93        8 3.04    2
#>    S011-001      9.72        5 2.94    1
#>    S011-002      6.78        5 1.26    0
#> 
#> Top attributes (signed funnel z-score; ratio to study mean contribution; share, %):
#>     attribute direction ratio share level  metric      z flag
#>    visit_mode two-sided 5.081 55.88 phone  2.8116  5.124    2
#>         cont1 two-sided 0.842  9.26  <NA>  0.1170  1.640    0
#>         cont2 two-sided 1.095 12.05  <NA>  0.0506  1.167    0
#>         cont3 two-sided 0.525  5.77  <NA>  0.0939  0.968    0
#>         grade     under 0.340  3.74  <NA> -0.0270 -0.408    0
#>  dose_reduced     under 0.538  5.91  <NA> -0.1328 -0.402    0
#>        count1     under 0.671  7.38  <NA>  0.0636  0.229    0
```

## 6. Levels over visits

The alluvial plot shows how patients move between the levels of a
binary, nominal or ordinal attribute from visit to visit. Sites flagged
for the attribute get their own facet; all other sites are pooled into
the last facet for comparison. It needs the ggalluvial package.

`S004` records lower grades than the other sites:

``` r

plot(scr, "alluvial", attribute = "grade")
```

![](categorical-attributes_files/figure-html/alluvial-grade-1.png)

`S020` never records a dose reduction:

``` r

plot(scr, "alluvial", attribute = "dose_reduced")
```

![](categorical-attributes_files/figure-html/alluvial-dose-1.png)

`S011` records many phone visits:

``` r

plot(scr, "alluvial", attribute = "visit_mode")
```

![](categorical-attributes_files/figure-html/alluvial-mode-1.png)

## 7. Bring your own model

[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
scores predictions from any model. For categorical attributes they are
probabilities:

- binary: one column named like the attribute with the probability of
  the second level (`TRUE`);
- nominal: one column per level, `<attribute>_<level>`, summing to 1 per
  visit;
- ordinal: one column with the predicted rank.

Here a regression per attribute predicts the categorical attributes: a
linear model predicts the grade rank from `cont1` and a logistic
regression the probability of a dose reduction from the grade. The other
attributes are predicted by their study mean, or share, at each visit.
The scorer takes the same `types` and overrides as
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md),
here the cumulative count and Pearson residuals for `dose_reduced`, and
prints the settings it used:

``` r

mode_shares <- trial |>
  count(visit, visit_mode) |>
  mutate(share = n / sum(n), .by = visit) |>
  select(-n) |>
  pivot_wider(names_from = visit_mode, values_from = share,
              names_prefix = "visit_mode_", values_fill = 0)

grade_model <- lm(as.integer(grade) ~ cont1, data = trial)
dose_model <- glm(dose_reduced ~ grade, family = binomial, data = trial)

pred_regression <- trial |>
  mutate(across(c(cont1, cont2, cont3, count1), \(x) mean(x)),
         .by = visit) |>
  select(-visit_mode) |>
  left_join(mode_shares, by = "visit") |>
  mutate(
    grade = predict(grade_model, newdata = trial),
    dose_reduced = predict(dose_model, newdata = trial, type = "response")
  )

scr_regression <- hsps(trial, pred_regression, attributes = attrs,
                       directions = directions, types = types,
                       residuals = c(dose_reduced = "pearson"))
scr_regression
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 30 | patients: 542 | visits: 3244 
#>       attribute             type transform residuals overridden
#>           cont1       continuous      none        sd           
#>           cont2       continuous      none        sd           
#>           cont3       continuous      none        sd           
#>          count1 cumulative_count      none        sd           
#>           grade          ordinal      rank        sd           
#>    dose_reduced           binary indicator   pearson  residuals
#>      visit_mode          nominal indicator     brier           
#>   flagged sites: 1 
#>    higher than expected:
#>    - S011 (score 4.165)
#>   flagged site x attribute combinations: 11 
#>   flagged patients: 28 (16 higher, 12 lower than expected) 
#>   flagged patient x attribute combinations: 139
```

``` r

scr_regression$attribute_scores |>
  semi_join(injected, by = c("site_id", "attribute")) |>
  select(site_id, attribute, level, metric, z, flag)
#>   site_id    attribute  level     metric         z flag
#> 1    S004        grade   <NA> -0.3659333 -3.333081   -2
#> 2    S020 dose_reduced   <NA> -0.4556865 -3.464543   -2
#> 3    S011   visit_mode clinic -1.5632162 -4.678071   -2
#> 4    S011   visit_mode remote -0.2182583 -1.188905    0
#> 5    S011   visit_mode  phone  2.9878194  5.192849    2
```

All three injected anomalies are found, the under-grading at `S004`
because grades are predicted from `cont1`.

## Assumptions

- The kind of an attribute follows from its column type. Check the types
  before modelling: numeric codes of categories are treated as numbers.
- Ordinal attributes are coded by rank, so the distance between
  neighbouring levels is the same everywhere.
- Nominal attributes have at most 7 levels by default
  (`autoencoder(max_levels = )`); group rare levels rather than raising
  the limit far, since rare levels are estimated from few values.
- Levels are fixed when the model is fitted; new data with other levels
  are rejected.
