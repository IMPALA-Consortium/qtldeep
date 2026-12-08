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
prepares per-subject sequences and fits the LSTM autoencoder; it returns
the model only.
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
  attributes = sim$attributes$name,
  n_runs = 3, seed = 123,
  model_args = list(epochs = 15, latent_dim = 8, hidden_dim = 16)
)
#> --- ensemble run 1/3
#> epoch 1/15 - loss 1.0168
#> epoch 2/15 - loss 0.9765
#> epoch 3/15 - loss 0.9131
#> epoch 4/15 - loss 0.8747
#> epoch 5/15 - loss 0.8553
#> epoch 6/15 - loss 0.8029
#> epoch 7/15 - loss 0.7558
#> epoch 8/15 - loss 0.7355
#> epoch 9/15 - loss 0.7184
#> epoch 10/15 - loss 0.6988
#> epoch 11/15 - loss 0.6800
#> epoch 12/15 - loss 0.6669
#> epoch 13/15 - loss 0.6562
#> epoch 14/15 - loss 0.6491
#> epoch 15/15 - loss 0.6415
#> --- ensemble run 2/3
#> epoch 1/15 - loss 1.0171
#> epoch 2/15 - loss 0.9837
#> epoch 3/15 - loss 0.8962
#> epoch 4/15 - loss 0.8319
#> epoch 5/15 - loss 0.8007
#> epoch 6/15 - loss 0.7842
#> epoch 7/15 - loss 0.7704
#> epoch 8/15 - loss 0.7505
#> epoch 9/15 - loss 0.7225
#> epoch 10/15 - loss 0.6955
#> epoch 11/15 - loss 0.6678
#> epoch 12/15 - loss 0.6546
#> epoch 13/15 - loss 0.6490
#> epoch 14/15 - loss 0.6426
#> epoch 15/15 - loss 0.6371
#> --- ensemble run 3/3
#> epoch 1/15 - loss 1.0085
#> epoch 2/15 - loss 0.9919
#> epoch 3/15 - loss 0.9411
#> epoch 4/15 - loss 0.8608
#> epoch 5/15 - loss 0.8001
#> epoch 6/15 - loss 0.7705
#> epoch 7/15 - loss 0.7469
#> epoch 8/15 - loss 0.7329
#> epoch 9/15 - loss 0.7200
#> epoch 10/15 - loss 0.7105
#> epoch 11/15 - loss 0.7027
#> epoch 12/15 - loss 0.6962
#> epoch 13/15 - loss 0.6884
#> epoch 14/15 - loss 0.6800
#> epoch 15/15 - loss 0.6702
```

``` r

m
#> qtldeep autoencoder
#>   model: lstm_ae | runs: 3 
#>   attributes: cont1, cont2, cont3, cont4, count1, bin1 
#>   data: Reference to `trial` (3600 rows, 9 columns)
scr <- score(m, method = "ecdf",
              directions = c(rep("two-sided", 4), "under", "under"),
              labels = sim$site_labels)
scr
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: mean, alpha: 2.598, q: 0.635)
#>   sites: 24 | patients: 600 | visits: 3600 
#>   flagged sites: 8 of 24 
#>    - S022 (score 2.922)
#>    - S016 (score 2.693)
#>    - S002 (score 2.625)
#>    - S001 (score 2.62)
#>    - S015 (score 2.619)
#>    - S007 (score 2.606)
#>    - S009 (score 2.602)
#>    - S014 (score 2.601)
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
#>   Site score (g2 = mean): 2.62, threshold 2.6 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits site_id
#>    S001-021      5.06        6    S001
#>    S001-010      3.44        6    S001
#>    S001-015      3.31        6    S001
#>    S001-018      3.11        6    S001
#>    S001-006      2.85        6    S001
#> 
#> Top attributes (ratio to study mean contribution; share, %):
#>  attribute direction ratio share
#>      cont2 two-sided 1.240 21.77
#>      cont4 two-sided 1.081 18.99
#>      cont1 two-sided 1.050 18.43
#>      cont3 two-sided 0.998 17.54
#>     count1     under 0.855 15.02
#>       bin1     under 0.469  8.24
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
#>   alpha: 2.693 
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
#> epoch 1/15 - loss 1.0037
#> epoch 2/15 - loss 0.9753
#> epoch 3/15 - loss 0.9117
#> epoch 4/15 - loss 0.8612
#> epoch 5/15 - loss 0.8232
#> epoch 6/15 - loss 0.7928
#> epoch 7/15 - loss 0.7689
#> epoch 8/15 - loss 0.7266
#> epoch 9/15 - loss 0.7078
#> epoch 10/15 - loss 0.7012
#> epoch 11/15 - loss 0.6934
#> epoch 12/15 - loss 0.6834
#> epoch 13/15 - loss 0.6674
#> epoch 14/15 - loss 0.6483
#> epoch 15/15 - loss 0.6380
#> --- method: ae
#> epoch 1/15 - loss 0.9701
#> epoch 2/15 - loss 0.7690
#> epoch 3/15 - loss 0.6918
#> epoch 4/15 - loss 0.6639
#> epoch 5/15 - loss 0.6366
#> epoch 6/15 - loss 0.6101
#> epoch 7/15 - loss 0.5764
#> epoch 8/15 - loss 0.5621
#> epoch 9/15 - loss 0.5300
#> epoch 10/15 - loss 0.5015
#> epoch 11/15 - loss 0.4934
#> epoch 12/15 - loss 0.4821
#> epoch 13/15 - loss 0.4787
#> epoch 14/15 - loss 0.4675
#> epoch 15/15 - loss 0.4665
#> --- method: zscore
#>    method       auc precision    recall  f1
#> 1 lstm_ae 0.3809524         0 0.0000000 0.0
#> 2      ae 0.6984127         0 0.0000000 0.0
#> 3  zscore 1.0000000         1 0.6666667 0.8
```
