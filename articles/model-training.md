# Training a model: settings, early stopping and cross-fitting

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
library(purrr)
library(ggplot2)
```

[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
hold the settings that control how a model is trained. Most have
defaults that suit any trial; some depend on the size of the data and
are derived from it when the model is fitted. This vignette shows how
participant characteristics such as country enter the model, how masking
makes the model use them, which settings are chosen for you, how
training decides when to stop, with participants held out or with
cross-fitting over sites, and how to override the settings.

## 1. Covariates

Characteristics of a participant such as country or age group can
explain part of what is expected: participants in some countries report
more events than in others. `covariates` passes them to the model as
input only. The decoder receives them next to the latent code, so
expected values can differ between countries, but covariates are never
predicted, never part of the loss and never scored.

In this trial, participants at the first five sites come from a country
that reports three more events per visit:

``` r

trial_country <- simulate_trial(n_sites = 10, subjects_per_site = 10,
                                n_visits = 6, counts = "per_visit",
                                seed = 1)$data |>
  mutate(
    country = if_else(site_id %in% sprintf("S%03d", 1:5), "high", "low"),
    count1 = if_else(country == "high", count1 + 3L, count1)
  )

m_country <- autoencoder(trial_country, time = "day",
                         attributes = c("cont1", "count1"),
                         covariates = "country",
                         types = c(count1 = "count"), seed = 1,
                         verbose = FALSE)
m_country
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 21 of max 231 | refit 
#>    attribute       type transform    loss residuals
#>        cont1 continuous      none   huber        sd
#>       count1      count      none poisson   poisson
#>   covariates: country (binary) 
#>   data: Reference to `trial_country` (600 rows, 7 columns)
```

Per country, the model expects about as many events as were observed:

``` r

predict(m_country, trial_country) |>
  select(subject_id, visit, predicted = count1) |>
  left_join(trial_country, by = c("subject_id", "visit")) |>
  group_by(country) |>
  summarise(observed = mean(count1), predicted = mean(predicted))
#> # A tibble: 2 × 3
#>   country observed predicted
#>   <chr>      <dbl>     <dbl>
#> 1 high        4.82      4.82
#> 2 low         1.56      1.61
```

How much of this comes from the covariate shows when the same
participants are predicted once as from the high and once as from the
low country:

``` r

expected_events <- function(label) {
  predict(m_country, mutate(trial_country, country = label)) |>
    summarise(country = label, expected_events = mean(count1))
}
bind_rows(expected_events("high"), expected_events("low"))
#>   country expected_events
#> 1    high        3.279155
#> 2     low        3.128829
```

Both rows average over all participants, half of them from the high
country, so both are close to the overall mean. They differ only in the
label: the rest of the three-event difference the model takes from each
participant’s own observed events, which the encoder reads.

### Covariates with masking

A model that reads the events it predicts hardly needs the country. With
`masking = "attribute"`, an attribute is masked at all visits of a
participant, like a missing value, and the model is trained to predict
it from the other attributes, the covariates and time.
[`predict()`](https://rdrr.io/r/stats/predict.html) and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
then predict every attribute while it is masked, so a participant’s own
events no longer explain their expected events:

``` r

m_masked <- autoencoder(trial_country, time = "day",
                        attributes = c("cont1", "count1"),
                        covariates = "country",
                        types = c(count1 = "count"),
                        model = lstm(masking = "attribute"), seed = 1,
                        verbose = FALSE)
m_masked
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 | masking: attribute (rate 0.2) 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 89 of max 231 | refit 
#>    attribute       type transform    loss residuals
#>        cont1 continuous      none   huber        sd
#>       count1      count      none poisson   poisson
#>   covariates: country (binary) 
#>   data: Reference to `trial_country` (600 rows, 7 columns)
```

Per country, the expected events still match the observed ones:

``` r

predict(m_masked, trial_country) |>
  select(subject_id, visit, predicted = count1) |>
  left_join(trial_country, by = c("subject_id", "visit")) |>
  group_by(country) |>
  summarise(observed = mean(count1), predicted = mean(predicted))
#> # A tibble: 2 × 3
#>   country observed predicted
#>   <chr>      <dbl>     <dbl>
#> 1 high        4.82      4.75
#> 2 low         1.56      1.67
```

But now they come from the country. Relabelling the same participants
moves their expected events by about the three events per visit built
into the data:

``` r

expected_events_masked <- function(label) {
  predict(m_masked, mutate(trial_country, country = label)) |>
    summarise(country = label, expected_events = mean(count1))
}
bind_rows(expected_events_masked("high"), expected_events_masked("low"))
#>   country expected_events
#> 1    high        4.686454
#> 2     low        1.706712
```

A site that reports fewer events than its country leads us to expect now
leaves residuals, instead of being reproduced from its own events.
Masking also reveals values that are wrong but plausible, such as values
swapped between participants, see section Masking of
[`?autoencoder`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).
Prediction takes one pass per attribute, or `ceiling(1 / mask_rate)`
passes with `masking = "value"`.

Predictions hold the attributes only:

``` r

predict(m_country, trial_country) |>
  head()
#>   site_id subject_id visit day      cont1   count1
#> 1    S001   S001-001     1   0 -0.4763961 5.417255
#> 2    S001   S001-001     2  14 -0.4633095 5.441164
#> 3    S001   S001-001     3  28 -0.4424736 5.480601
#> 4    S001   S001-001     4  42 -0.4084126 5.565969
#> 5    S001   S001-001     5  56 -0.3488480 5.649136
#> 6    S001   S001-001     6  70 -0.1827867 6.142318
```

A covariate is constant within each participant and has no missing
values. A level found at a single site stops the fit: the covariate
would identify that site, and the model would learn the site’s anomaly
as expected. Levels at fewer than 3 sites or with fewer than 10
participants give a warning; merge rare levels or use a coarser
grouping, such as region instead of country. A level not seen in
training gives a warning when predicting; these participants get no
effect of the covariate.

## 2. A trial

The remaining sections use a trial without covariates.

``` r

sim <- simulate_trial(n_sites = 10, subjects_per_site = 10, n_visits = 6,
                      seed = 1)
trial <- sim$data
attrs <- sim$attributes$name
types <- setNames(sim$attributes$type, sim$attributes$name)
```

## 3. Settings derived from data size

A model is trained in epochs, passes over the data, each split into
batches; every batch updates the model once. With a fixed batch size and
number of epochs, a small trial gets few, noisy updates and a large
trial many, slow ones. `epochs` and `batch_size` are therefore `NULL` by
default and derived from the number of training units $`n`$,
participants for
[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and visits for
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md):

- the batch size is $`n / 30`$ rounded, within 8 to 128 participants
  ([`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
  or 32 to 512 visits
  ([`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)),
  so each epoch has about 30 batches;
- the number of epochs gives about 3,000 updates in total, within 20 to
  300. 

| Participants | Batch size | Batches per epoch | Epochs |
|-------------:|-----------:|------------------:|-------:|
|           40 |          8 |                 5 |    300 |
|          480 |         16 |                30 |    100 |
|        6,000 |        128 |                47 |     64 |

Before fitting, the settings are not known yet:

``` r

lstm()
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: NULL
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 1e-04
#>   validation: NULL
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
#>   bidirectional: FALSE
#>   masking: none
#>   mask_rate: 0.2
```

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
derives them when it fits the model, here at most 231 epochs of 8
participants for 100 participants; the printed model shows them:

``` r

m <- autoencoder(trial, time = "day", attributes = attrs, types = types,
                 seed = 1, verbose = FALSE)
m
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 21 of max 231 | refit 
#>    attribute             type transform  loss residuals
#>        cont1       continuous      none huber        sd
#>        cont2       continuous      none huber        sd
#>        cont3       continuous      none huber        sd
#>        cont4       continuous      none huber        sd
#>       count1 cumulative_count      none huber        sd
#>         bin1           binary indicator   bce     brier
#>   data: Reference to `trial` (600 rows, 10 columns)
```

The fitted model keeps the settings it was trained with, marking the
derived ones:

``` r

m$model
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: 231 (derived)
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: 8 (derived)
#>   weight_decay: 1e-04
#>   validation: 0.2 (derived)
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
#>   bidirectional: FALSE
#>   masking: none
#>   mask_rate: 0.2
```

## 4. Early stopping on held-out participants

A model trained for too long adapts to single participants and sites,
including the anomalies it should find, and hides them in the residuals.
Training is therefore regularized by default.

**Weight decay** shrinks the weights a little at every update
(`weight_decay = 1e-4`), so the model prefers simple patterns.

**Early stopping** holds out a share of the participants (`validation`),
drawn within sites and never split. After every epoch, the loss on their
observed values is computed. Improvements smaller than `tolerance`
(default 3%) do not count: training stops once the loss has not fallen
by more than that for `patience` epochs (default 10), and keeps the
weights of the earliest epoch within 3% of the lowest loss, close to the
elbow of the curve rather than at a minimum that is only marginally
lower. `epochs` is then only an upper limit. Left `NULL`, `validation`
holds out 10% of the participants, at least 20 and at most 200, and no
one below 40 participants; here 20 of the 100 participants.

The plot shows the loss per epoch on the training participants (solid)
and on the held-out participants (dashed), with the best epoch dotted:

``` r

plot(m)
```

![](model-training_files/figure-html/plot-training-1.png)

The loss on the held-out participants levels off after about 20 epochs.
The best epoch is 21, the first within 3% of the lowest loss, and
training stopped ten epochs later, at epoch 31 of at most 231; training
further would only fit the training participants more closely.

**Tolerance.** With `tolerance = 0`, every improvement counts, however
small, and the best epoch is the one with the lowest loss:

``` r

m_strict <- autoencoder(trial, time = "day", attributes = attrs,
                        types = types, model = lstm(tolerance = 0),
                        seed = 1, verbose = FALSE)
best_epochs <- c(
  default = m$models[[1]]$training$best_epoch,
  strict = m_strict$models[[1]]$training$best_epoch
)
best_epochs
#> default  strict 
#>      21      37
plot(m_strict)
```

![](model-training_files/figure-html/tolerance-1.png)

Without tolerance, the tiny improvements on the flat part of the curve
keep training going until epoch 47, and the best epoch moves from 21 to
37 for a loss that is less than 3% lower. Those extra epochs mostly fit
the training participants more closely, which is what early stopping is
meant to prevent.

**Refit.** The held-out participants are still scored, but the
early-stopped model has not seen them. By default (`refit = TRUE`), the
model is therefore trained again on all participants for the best number
of epochs. `refit = FALSE` keeps the early-stopped model and saves this
second training:

``` r

m_no_refit <- autoencoder(trial, time = "day", attributes = attrs,
                          types = types, model = lstm(refit = FALSE),
                          seed = 1, verbose = FALSE)
m_no_refit
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 21 of max 231 
#>    attribute             type transform  loss residuals
#>        cont1       continuous      none huber        sd
#>        cont2       continuous      none huber        sd
#>        cont3       continuous      none huber        sd
#>        cont4       continuous      none huber        sd
#>       count1 cumulative_count      none huber        sd
#>         bin1           binary indicator   bce     brier
#>   data: Reference to `trial` (600 rows, 10 columns)
```

## 5. Cross-fitting over sites

A model trained on all sites has seen every site it later scores. It can
learn what a site reports, including an anomaly, and reproduce it, so
the anomaly shrinks in the residuals. `autoencoder(cross_fit = TRUE)`
splits the sites into folds of similar numbers of participants, trains
one model per fold on the other folds and scores every site with the
model that did not see it. Left `NULL`, `site_folds` is 5, one site per
fold below 10 sites; below 4 sites the model is fitted without
cross-fitting.

The fold models are trained together. After every epoch, each
participant’s loss under the model of its own fold is computed; all
participants are out of fold for one model, so none needs to be held out
and there is no refit. `validation`, `tolerance` and `refit` are not
used.

``` r

m_cross_fit <- autoencoder(trial, time = "day", attributes = attrs,
                           types = types, cross_fit = TRUE, seed = 1,
                           verbose = FALSE)
m_cross_fit
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | cross-fitting with 5 folds of sites | best epoch 31 of max 231 (one-standard-error rule) 
#>    attribute             type transform  loss residuals
#>        cont1       continuous      none huber        sd
#>        cont2       continuous      none huber        sd
#>        cont3       continuous      none huber        sd
#>        cont4       continuous      none huber        sd
#>       count1 cumulative_count      none huber        sd
#>         bin1           binary indicator   bce     brier
#>   data: Reference to `trial` (600 rows, 10 columns)
```

The plot shows the mean training loss of the fold models (solid) and the
mean out-of-fold loss (dashed) with a band of one standard error:

``` r

plot(m_cross_fit)
```

![](model-training_files/figure-html/plot-cross-fit-1.png)

Cross-fitting trains one model per fold, so it takes about as many times
longer as there are folds.

## 6. Tolerance and the one-standard-error rule

The two ways of stopping choose the best epoch by different margins
above the lowest loss:

- **tolerance**, with held-out participants: the earliest epoch whose
  loss is within a fixed share, 3%, of the lowest loss;
- **one standard error**, with cross-fitting: the earliest epoch whose
  mean out-of-fold loss is within one standard error, taken at the
  lowest mean, of the lowest mean. Training also stops once the mean has
  not fallen by more than one standard error for `patience` epochs.

The standard error measures how much the mean loss would vary with other
participants, so the second margin follows the uncertainty of the loss:
an epoch counts as better only if it is clearly better. Both margins can
be drawn on the out-of-fold loss of the cross-fitted model:

``` r

stopping_margins <- function(training, tolerance = 0.03) {
  losses <- tibble(epoch = seq_along(training$mean_loss),
                   loss = training$mean_loss, se = training$se)
  lowest <- losses |>
    slice_min(loss, n = 1, with_ties = FALSE)
  tibble(
    rule = c("tolerance (3%)", "one standard error"),
    limit = c(pull(lowest, loss) * (1 + tolerance),
              pull(lowest, loss) + pull(lowest, se))
  ) |>
    mutate(best_epoch = map_int(limit, \(limit) {
      losses |>
        filter(loss <= limit) |>
        pull(epoch) |>
        min()
    }))
}

cross_fit_training <- m_cross_fit$models[[1]]$training
margins <- stopping_margins(cross_fit_training)
margins
#> # A tibble: 2 × 3
#>   rule               limit best_epoch
#>   <chr>              <dbl>      <int>
#> 1 tolerance (3%)     0.479         29
#> 2 one standard error 0.477         31
```

``` r

out_of_fold <- tibble(epoch = seq_along(cross_fit_training$mean_loss),
                      loss = cross_fit_training$mean_loss,
                      se = cross_fit_training$se)

ggplot(out_of_fold, aes(epoch, loss)) +
  geom_ribbon(aes(ymin = loss - se, ymax = loss + se), fill = "grey85") +
  geom_line() +
  geom_hline(data = margins, aes(yintercept = limit, colour = rule),
             linetype = "dashed") +
  geom_vline(data = margins, aes(xintercept = best_epoch, colour = rule),
             linetype = "dotted") +
  coord_cartesian(xlim = c(15, NA),
                  ylim = min(out_of_fold$loss) * c(0.97, 1.1)) +
  labs(x = "Epoch", y = "Mean out-of-fold loss", colour = NULL,
       subtitle = "Dashed: margin above the lowest loss; dotted: best epoch") +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![](model-training_files/figure-html/plot-margins-1.png)

With 100 participants, one standard error is 2.6% of the lowest loss,
close to the 3% tolerance, and both rules choose nearly the same epoch,
31 and 29.

## 7. Overriding settings

Values you set are kept as they are. Fewer epochs, for example, shorten
training at the cost of a less trained model; the batch size is still
derived:

``` r

lstm(epochs = 20L)
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: 20
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 1e-04
#>   validation: NULL
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
#>   bidirectional: FALSE
#>   masking: none
#>   mask_rate: 0.2
```

`weight_decay = 0` and `validation = 0` turn regularization off:

``` r

lstm(weight_decay = 0, validation = 0)
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: NULL
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 0
#>   validation: 0
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
#>   bidirectional: FALSE
#>   masking: none
#>   mask_rate: 0.2
```
