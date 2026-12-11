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
(e.g. adverse events). Counts are cumulative per participant and the
binary attribute is logical, so it is modelled and scored as a binary
attribute. The framework must flag them without any parametric
assumption.

## 2. Fit the autoencoder and score

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
orders each participant’s visits by study day (`time`), prepares
per-participant sequences and fits the LSTM autoencoder; it returns the
model only.
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
predicts with the model, computes direction-masked visit-level deviation
scores (Eq. 1-3) and, with `method = quantile_threshold()`, aggregates
them to patients and sites (Eq. 4-5), calibrates the threshold (Eq. 6-7)
and flags sites (Eq. 8). Here we declare the count and binary attributes
as under-reporting risks, so only negative residuals contribute for
them.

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
  model = lstm(epochs = 15, latent_dim = 8, hidden_dim = 16)
)
#> --- ensemble run 1/3
#> epoch 1/15 - loss 0.8141
#> epoch 2/15 - loss 0.7672
#> epoch 3/15 - loss 0.6993
#> epoch 4/15 - loss 0.6559
#> epoch 5/15 - loss 0.6215
#> epoch 6/15 - loss 0.5863
#> epoch 7/15 - loss 0.5592
#> epoch 8/15 - loss 0.5285
#> epoch 9/15 - loss 0.5106
#> epoch 10/15 - loss 0.5023
#> epoch 11/15 - loss 0.4951
#> epoch 12/15 - loss 0.4889
#> epoch 13/15 - loss 0.4853
#> epoch 14/15 - loss 0.4791
#> epoch 15/15 - loss 0.4680
#> --- ensemble run 2/3
#> epoch 1/15 - loss 0.8460
#> epoch 2/15 - loss 0.7777
#> epoch 3/15 - loss 0.6989
#> epoch 4/15 - loss 0.6484
#> epoch 5/15 - loss 0.6068
#> epoch 6/15 - loss 0.5661
#> epoch 7/15 - loss 0.5270
#> epoch 8/15 - loss 0.5076
#> epoch 9/15 - loss 0.4938
#> epoch 10/15 - loss 0.4846
#> epoch 11/15 - loss 0.4720
#> epoch 12/15 - loss 0.4554
#> epoch 13/15 - loss 0.4441
#> epoch 14/15 - loss 0.4371
#> epoch 15/15 - loss 0.4301
#> --- ensemble run 3/3
#> epoch 1/15 - loss 0.8310
#> epoch 2/15 - loss 0.7927
#> epoch 3/15 - loss 0.7174
#> epoch 4/15 - loss 0.6401
#> epoch 5/15 - loss 0.5716
#> epoch 6/15 - loss 0.5277
#> epoch 7/15 - loss 0.5055
#> epoch 8/15 - loss 0.4956
#> epoch 9/15 - loss 0.4868
#> epoch 10/15 - loss 0.4799
#> epoch 11/15 - loss 0.4692
#> epoch 12/15 - loss 0.4515
#> epoch 13/15 - loss 0.4386
#> epoch 14/15 - loss 0.4304
#> epoch 15/15 - loss 0.4256
```

``` r

m
#> qtldeep autoencoder
#>   model: lstm | runs: 3 | Huber delta: 1 
#>    attribute       type transform  loss residuals
#>        cont1 continuous      none huber        sd
#>        cont2 continuous      none huber        sd
#>        cont3 continuous      none huber        sd
#>        cont4 continuous      none huber        sd
#>       count1 continuous      none huber        sd
#>         bin1     binary indicator   bce     brier
#>   data: Reference to `trial` (3600 rows, 10 columns)
scr <- score(m,
             directions = c(rep("two-sided", 4), "under", "under"),
             method = quantile_threshold(labels = sim$site_labels))
scr
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: mean, alpha: 2.454, q: 0.635)
#>   sites: 24 | patients: 600 | visits: 3600 
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1 continuous      none        sd
#>         bin1     binary indicator     brier
#>   flagged sites: 8 of 24 
#>    - S001 (score 2.766)
#>    - S022 (score 2.689)
#>    - S017 (score 2.651)
#>    - S016 (score 2.555)
#>    - S002 (score 2.532)
#>    - S009 (score 2.519)
#>    - S005 (score 2.499)
#>    - S007 (score 2.488)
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
#>   Site score (g2 = mean): 2.77, threshold 2.45 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits site_id
#>    S001-021      5.81        6    S001
#>    S001-010      3.68        6    S001
#>    S001-015      3.43        6    S001
#>    S001-018      3.42        6    S001
#>    S001-013      2.91        6    S001
#> 
#> Top attributes (ratio to study mean contribution; share, %):
#>  attribute direction ratio share
#>     count1     under  2.06  26.4
#>       bin1     under  1.29  16.5
#>      cont2 two-sided  1.28  16.4
#>      cont4 two-sided  1.12  14.3
#>      cont1 two-sided  1.03  13.2
#>      cont3 two-sided  1.03  13.2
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
#>   alpha: 2.573 
#>   q: 0.635  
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
#> epoch 1/15 - loss 0.8243
#> epoch 2/15 - loss 0.7718
#> epoch 3/15 - loss 0.6862
#> epoch 4/15 - loss 0.6117
#> epoch 5/15 - loss 0.5616
#> epoch 6/15 - loss 0.5277
#> epoch 7/15 - loss 0.5044
#> epoch 8/15 - loss 0.4847
#> epoch 9/15 - loss 0.4612
#> epoch 10/15 - loss 0.4483
#> epoch 11/15 - loss 0.4380
#> epoch 12/15 - loss 0.4316
#> epoch 13/15 - loss 0.4261
#> epoch 14/15 - loss 0.4220
#> epoch 15/15 - loss 0.4191
#> --- method: ae
#> epoch 1/15 - loss 0.7644
#> epoch 2/15 - loss 0.6091
#> epoch 3/15 - loss 0.5510
#> epoch 4/15 - loss 0.5107
#> epoch 5/15 - loss 0.4965
#> epoch 6/15 - loss 0.4828
#> epoch 7/15 - loss 0.4762
#> epoch 8/15 - loss 0.4727
#> epoch 9/15 - loss 0.4655
#> epoch 10/15 - loss 0.4599
#> epoch 11/15 - loss 0.4576
#> epoch 12/15 - loss 0.4525
#> epoch 13/15 - loss 0.4442
#> epoch 14/15 - loss 0.4230
#> epoch 15/15 - loss 0.4069
#> --- method: zscore
#>    method       auc precision    recall  f1
#> 1 lstm_ae 0.8730159       0.5 0.3333333 0.4
#> 2      ae 0.5714286       0.0 0.0000000 0.0
#> 3  zscore 0.9841270       1.0 0.6666667 0.8
```
