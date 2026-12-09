# End-to-end workflow with qtldeep

This vignette reproduces a simulated case study: a trial with an
injected under-reporting anomaly, monitored with the LSTM autoencoder
coupled to the non-parametric hierarchical scoring framework.

## 1. Simulate a trial

``` r

sim <- simulate_trial(
  n_sites = 24, subjects_per_site = 25, n_visits = 6,
  anomaly = "under", anomaly_fraction = 0.125, effect_size = 1.5,
  seed = 42
)
sim
#> Simulated trial (qtldeep)
#>   sites:24 (3 anomalous: 'under')
#>   subjects: 600 
#>   visits: 3600 
#>   attributes: cont1, cont2, cont3, cont4, count1, bin1
```

Three of the 24 sites under-report their count and binary attributes
(e.g. adverse events). The framework must flag them without any
parametric assumption.

## 2. Fit the autoencoder and score

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
orders each participant’s visits by study day (`time`), prepares
per-participant sequences and fits the LSTM autoencoder; it returns the
model only.
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
predicts with the model, computes direction-masked visit-level deviation
scores (Eq. 1-3) and, with `method = "ecdf"`, aggregates them to
patients and sites (Eq. 4-5), calibrates the threshold (Eq. 6-7) and
flags sites (Eq. 8). Here we declare the count and binary attributes as
under-reporting risks, so only negative residuals contribute for them.

This vignette follows the paper’s empirical quantile scoring, explained
step by step in
[`vignette("ecdf-scoring")`](https://impala-consortium.github.io/qtldeep/articles/ecdf-scoring.md).
The default funnel scoring, which corrects for site size, is shown in
[`vignette("funnel-scoring")`](https://impala-consortium.github.io/qtldeep/articles/funnel-scoring.md).

``` r

trial <- sim$data
m <- autoencoder(
  trial,
  time = "day",
  attributes = sim$attributes$name,
  n_runs = 3, seed = 123,
  model_args = list(epochs = 15, latent_dim = 8, hidden_dim = 16)
)
#> --- ensemble run 1/3
#> epoch 1/15 - loss 1.0092
#> epoch 2/15 - loss 0.9891
#> epoch 3/15 - loss 0.9215
#> epoch 4/15 - loss 0.8731
#> epoch 5/15 - loss 0.8419
#> epoch 6/15 - loss 0.7967
#> epoch 7/15 - loss 0.7782
#> epoch 8/15 - loss 0.7431
#> epoch 9/15 - loss 0.7149
#> epoch 10/15 - loss 0.6933
#> epoch 11/15 - loss 0.6661
#> epoch 12/15 - loss 0.6544
#> epoch 13/15 - loss 0.6457
#> epoch 14/15 - loss 0.6406
#> epoch 15/15 - loss 0.6348
#> --- ensemble run 2/3
#> epoch 1/15 - loss 1.0231
#> epoch 2/15 - loss 0.9750
#> epoch 3/15 - loss 0.9075
#> epoch 4/15 - loss 0.8590
#> epoch 5/15 - loss 0.8150
#> epoch 6/15 - loss 0.7697
#> epoch 7/15 - loss 0.7355
#> epoch 8/15 - loss 0.7218
#> epoch 9/15 - loss 0.7096
#> epoch 10/15 - loss 0.7007
#> epoch 11/15 - loss 0.6946
#> epoch 12/15 - loss 0.6890
#> epoch 13/15 - loss 0.6856
#> epoch 14/15 - loss 0.6827
#> epoch 15/15 - loss 0.6790
#> --- ensemble run 3/3
#> epoch 1/15 - loss 1.0117
#> epoch 2/15 - loss 0.9780
#> epoch 3/15 - loss 0.9113
#> epoch 4/15 - loss 0.8499
#> epoch 5/15 - loss 0.7968
#> epoch 6/15 - loss 0.7511
#> epoch 7/15 - loss 0.7292
#> epoch 8/15 - loss 0.7152
#> epoch 9/15 - loss 0.6936
#> epoch 10/15 - loss 0.6646
#> epoch 11/15 - loss 0.6514
#> epoch 12/15 - loss 0.6428
#> epoch 13/15 - loss 0.6324
#> epoch 14/15 - loss 0.6231
#> epoch 15/15 - loss 0.6146
```

``` r

m
#> qtldeep autoencoder
#>   model: lstm_ae | runs: 3 
#>   attributes: cont1, cont2, cont3, cont4, count1, bin1 
#>   data: Reference to `trial` (3600 rows, 10 columns)
scr <- score(m, method = "ecdf",
              directions = c(rep("two-sided", 4), "under", "under"),
              labels = sim$site_labels)
scr
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: mean, alpha: 2.553, q: 0.685)
#>   sites: 24 | patients: 600 | visits: 3600 
#>   flagged sites: 7 of 24 
#>    - S022 (score 2.906)
#>    - S002 (score 2.722)
#>    - S001 (score 2.651)
#>    - S009 (score 2.636)
#>    - S016 (score 2.614)
#>    - S007 (score 2.597)
#>    - S015 (score 2.558)
```

Because true labels were supplied, the tail probability `q*` was tuned
by five-fold cross-validation to maximize the F1 score.

``` r

plot(scr)
```

![](qtldeep-workflow_files/figure-html/score-plot-1.png)

## 3. Inspect a flagged site

[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
traces the alert to the contributing patients and attributes. For ECDF
scores it ranks patients by their `g1` score and attributes by their
share of the deviation relative to the study. It works from the
residuals stored with the scores, so no data is needed.

``` r

flagged <- scr$flags$site_id[scr$flags$flagged][1]
dd <- inspect(scr, site_id = flagged)
dd
#> Inspection of site 'S001' (hsps_ecdf)
#>   Site score (g2 = mean): 2.65, threshold 2.55 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits site_id
#>    S001-021      4.90        6    S001
#>    S001-010      3.57        6    S001
#>    S001-015      3.37        6    S001
#>    S001-006      3.04        6    S001
#>    S001-020      2.96        6    S001
#> 
#> Top attributes (ratio to study mean contribution; share, %):
#>  attribute direction ratio share
#>      cont2 two-sided 1.244 21.01
#>     count1     under 1.124 18.98
#>      cont1 two-sided 1.052 17.76
#>      cont4 two-sided 1.039 17.54
#>      cont3 two-sided 0.996 16.82
#>       bin1     under 0.467  7.89
plot(dd)
```

![](qtldeep-workflow_files/figure-html/drilldown-1.png)

## 4. Rolling recalibration

As adjudicated-clean data accrue, the threshold can be recalibrated on a
rolling window while down-weighting historical scores:

``` r

scores <- stats::setNames(scr$site_scores$E_site, scr$site_scores$site_id)
new_scores <- scores[1:12] * 1.1   # pretend: freshly adjudicated window
thr_new <- recalibrate_rolling(scores, new_scores, q = scr$threshold$q,
                               prior_weight = 0.5)
thr_new
#> Calibrated site alert threshold (qtldeep)
#>   alpha: 2.722 
#>   q: 0.685  
#>   calibration sites: 36
```

## 5. Benchmark against baselines

[`benchmark()`](https://impala-consortium.github.io/qtldeep/reference/benchmark.md)
compares the LSTM autoencoder, the feed-forward autoencoder and a global
z-score baseline against the true site labels:

``` r

benchmark(sim, methods = c("lstm_ae", "ae", "zscore"), q = 0.9,
          directions = c(rep("two-sided", 4), "under", "under"),
          model_args = list(lstm_ae = list(epochs = 15, hidden_dim = 16,
                                           seed = 1),
                            ae = list(epochs = 15, seed = 1)))
#> --- method: lstm_ae
#> epoch 1/15 - loss 1.0109
#> epoch 2/15 - loss 0.9693
#> epoch 3/15 - loss 0.8668
#> epoch 4/15 - loss 0.7988
#> epoch 5/15 - loss 0.7580
#> epoch 6/15 - loss 0.7315
#> epoch 7/15 - loss 0.7191
#> epoch 8/15 - loss 0.7102
#> epoch 9/15 - loss 0.6978
#> epoch 10/15 - loss 0.6895
#> epoch 11/15 - loss 0.6753
#> epoch 12/15 - loss 0.6572
#> epoch 13/15 - loss 0.6452
#> epoch 14/15 - loss 0.6385
#> epoch 15/15 - loss 0.6334
#> --- method: ae
#> epoch 1/15 - loss 0.9428
#> epoch 2/15 - loss 0.7522
#> epoch 3/15 - loss 0.6290
#> epoch 4/15 - loss 0.5670
#> epoch 5/15 - loss 0.5453
#> epoch 6/15 - loss 0.5367
#> epoch 7/15 - loss 0.5287
#> epoch 8/15 - loss 0.5222
#> epoch 9/15 - loss 0.5132
#> epoch 10/15 - loss 0.5119
#> epoch 11/15 - loss 0.5062
#> epoch 12/15 - loss 0.4986
#> epoch 13/15 - loss 0.5011
#> epoch 14/15 - loss 0.5031
#> epoch 15/15 - loss 0.4915
#> --- method: zscore
#>    method       auc precision    recall  f1
#> 1 lstm_ae 0.5079365       0.5 0.3333333 0.4
#> 2      ae 0.8888889       0.5 0.3333333 0.4
#> 3  zscore 1.0000000       1.0 0.6666667 0.8
```
