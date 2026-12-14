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
# epochs reduced from the default derived from the data to shorten runtime
m <- autoencoder(
  trial,
  time = "day",
  attributes = sim$attributes$name,
  n_runs = 3, seed = 123,
  model = lstm(epochs = 15, latent_dim = 8, hidden_dim = 16)
)
#> Derived from 600 participants: batch_size 20, validation 0.1
#> --- ensemble run 1/3
#> epoch 1/15 - loss 0.8223
#> epoch 2/15 - loss 0.7895
#> epoch 3/15 - loss 0.7459
#> epoch 4/15 - loss 0.7018
#> epoch 5/15 - loss 0.6555
#> epoch 6/15 - loss 0.6521
#> epoch 7/15 - loss 0.6111
#> epoch 8/15 - loss 0.5843
#> epoch 9/15 - loss 0.5702
#> epoch 10/15 - loss 0.5471
#> epoch 11/15 - loss 0.5240
#> epoch 12/15 - loss 0.5252
#> epoch 13/15 - loss 0.5021
#> epoch 14/15 - loss 0.4958
#> epoch 15/15 - loss 0.4888
#> Refit on all participants for 13 epochs
#> epoch 1/13 - loss 0.8173
#> epoch 2/13 - loss 0.7820
#> epoch 3/13 - loss 0.7331
#> epoch 4/13 - loss 0.6828
#> epoch 5/13 - loss 0.6488
#> epoch 6/13 - loss 0.6184
#> epoch 7/13 - loss 0.5902
#> epoch 8/13 - loss 0.5654
#> epoch 9/13 - loss 0.5407
#> epoch 10/13 - loss 0.5192
#> epoch 11/13 - loss 0.5078
#> epoch 12/13 - loss 0.4998
#> epoch 13/13 - loss 0.4936
#> --- ensemble run 2/3
#> epoch 1/15 - loss 0.8563
#> epoch 2/15 - loss 0.8117
#> epoch 3/15 - loss 0.7518
#> epoch 4/15 - loss 0.6961
#> epoch 5/15 - loss 0.6603
#> epoch 6/15 - loss 0.6287
#> epoch 7/15 - loss 0.5908
#> epoch 8/15 - loss 0.5669
#> epoch 9/15 - loss 0.5302
#> epoch 10/15 - loss 0.5144
#> epoch 11/15 - loss 0.5004
#> epoch 12/15 - loss 0.4966
#> epoch 13/15 - loss 0.4903
#> epoch 14/15 - loss 0.4778
#> epoch 15/15 - loss 0.4766
#> Refit on all participants for 14 epochs
#> epoch 1/14 - loss 0.8513
#> epoch 2/14 - loss 0.8008
#> epoch 3/14 - loss 0.7345
#> epoch 4/14 - loss 0.6785
#> epoch 5/14 - loss 0.6402
#> epoch 6/14 - loss 0.6050
#> epoch 7/14 - loss 0.5696
#> epoch 8/14 - loss 0.5334
#> epoch 9/14 - loss 0.5113
#> epoch 10/14 - loss 0.4986
#> epoch 11/14 - loss 0.4893
#> epoch 12/14 - loss 0.4778
#> epoch 13/14 - loss 0.4608
#> epoch 14/14 - loss 0.4497
#> --- ensemble run 3/3
#> epoch 1/15 - loss 0.8356
#> epoch 2/15 - loss 0.8123
#> epoch 3/15 - loss 0.7666
#> epoch 4/15 - loss 0.7082
#> epoch 5/15 - loss 0.6531
#> epoch 6/15 - loss 0.5797
#> epoch 7/15 - loss 0.5510
#> epoch 8/15 - loss 0.5256
#> epoch 9/15 - loss 0.5104
#> epoch 10/15 - loss 0.4971
#> epoch 11/15 - loss 0.4893
#> epoch 12/15 - loss 0.4752
#> epoch 13/15 - loss 0.4670
#> epoch 14/15 - loss 0.4536
#> epoch 15/15 - loss 0.4430
#> Refit on all participants for 13 epochs
#> epoch 1/13 - loss 0.8351
#> epoch 2/13 - loss 0.8072
#> epoch 3/13 - loss 0.7508
#> epoch 4/13 - loss 0.6830
#> epoch 5/13 - loss 0.6174
#> epoch 6/13 - loss 0.5575
#> epoch 7/13 - loss 0.5258
#> epoch 8/13 - loss 0.5067
#> epoch 9/13 - loss 0.4950
#> epoch 10/13 - loss 0.4870
#> epoch 11/13 - loss 0.4768
#> epoch 12/13 - loss 0.4633
#> epoch 13/13 - loss 0.4472
```

``` r

m
#> qtldeep autoencoder
#>   model: lstm | runs: 3 | Huber delta: 1 
#>   training: epochs 15 | batch size 20 (derived) 
#>   regularization: weight decay 1e-04 | held out 59 participants | best epoch 13, 14, 13 of max 15 | refit 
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
#>   ecdf (g1: mean, g2: mean, alpha: 2.654, q: 0.805)
#>   sites: 24 | patients: 600 | visits: 3600 
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1 continuous      none        sd
#>         bin1     binary indicator     brier
#>   flagged sites: 4 of 24 
#>    - S001 (score 2.932)
#>    - S017 (score 2.827)
#>    - S022 (score 2.716)
#>    - S005 (score 2.69)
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
#>   Site score (g2 = mean): 2.93, threshold 2.65 (flagged) 
#> 
#> Top patients:
#>  patient_id E_patient n_visits site_id
#>    S001-021      6.07        6    S001
#>    S001-018      3.74        6    S001
#>    S001-010      3.65        6    S001
#>    S001-015      3.50        6    S001
#>    S001-013      3.39        6    S001
#> 
#> Top attributes (ratio to study mean contribution; share, %):
#>  attribute direction ratio share
#>     count1     under  3.25  36.1
#>      cont2 two-sided  1.27  14.1
#>       bin1     under  1.24  13.8
#>      cont4 two-sided  1.16  12.9
#>      cont1 two-sided  1.08  11.9
#>      cont3 two-sided  1.02  11.3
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
#>   alpha: 2.84 
#>   q: 0.805  
#>   calibration sites: 36
```

## 5. Benchmark against baselines

[`benchmark()`](https://impala-consortium.github.io/qtldeep/reference/benchmark.md)
compares the LSTM autoencoder, the feed-forward autoencoder and a global
z-score baseline against the true site labels:

``` r

# fewer epochs than the default to shorten runtime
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
#> epoch 4/15 - loss 0.5106
#> epoch 5/15 - loss 0.4964
#> epoch 6/15 - loss 0.4828
#> epoch 7/15 - loss 0.4760
#> epoch 8/15 - loss 0.4723
#> epoch 9/15 - loss 0.4650
#> epoch 10/15 - loss 0.4594
#> epoch 11/15 - loss 0.4574
#> epoch 12/15 - loss 0.4530
#> epoch 13/15 - loss 0.4461
#> epoch 14/15 - loss 0.4260
#> epoch 15/15 - loss 0.4091
#> --- method: zscore
#>    method       auc precision    recall  f1
#> 1 lstm_ae 0.8730159       0.5 0.3333333 0.4
#> 2      ae 0.4920635       0.0 0.0000000 0.0
#> 3  zscore 0.9841270       1.0 0.6666667 0.8
```
