# Changelog

## qtldeep 0.5.0

### Models

- `lstm(masking = )` and `feedforward(masking = )` mask values in the
  input and train the model to predict them from the rest, so wrong but
  plausible values are no longer copied to the predictions:
  `"attribute"` masks an attribute at all visits of a participant,
  `"value"`
  ([`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
  only) single values.
  [`predict()`](https://rdrr.io/r/stats/predict.html) and
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
  predict every value while it is masked. Off by default.

## qtldeep 0.4.0

### Models

- `lstm(bidirectional = TRUE)` reads each participant’s visits in both
  directions in the encoder, as in the reference paper; the decoder is
  unchanged.

## qtldeep 0.3.0

### Models

- [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
  accepts covariates (`covariates`), such as country or age group:
  participant characteristics that condition the expected values but are
  never predicted or scored. Covariates must be constant within each
  participant and complete. A covariate level found at a single site is
  an error, levels at fewer than 3 sites or with fewer than 10
  participants give a warning, and levels unseen in training give a
  warning when predicting or scoring.
- Binary and nominal attributes with levels of fewer than 10
  participants give a warning when a model is fitted.

## qtldeep 0.2.0

### Scoring

- [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  scores observed values against predictions from any model: visit-level
  deviation scores from direction-masked residuals, aggregated to
  participants and sites, with a z-score per site and attribute.
- Funnel scoring (default,
  [`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)):
  site and participant z-scores that account for exposure and
  overdispersion, flagged at fixed limits (-3, -2, 2, 3).
- Empirical quantile scoring
  ([`quantile_threshold()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)),
  the method of the reference paper, with optional cross-validated
  tuning of the tail probability and rolling recalibration
  ([`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md)).
- Data types set how each attribute is transformed and scored
  ([`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md)):
  continuous, skewed (log scale), counts per visit (Poisson residuals),
  cumulative counts, binary, nominal (Brier) and ordinal attributes.
  Transformation and scoring method can be overridden per attribute.
- Missing values are left missing; a visit is scored on its observed
  attributes.
- Scores keep summaries and residuals only and reference the data by
  name; [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  recomputes visit-level scores and contributions.
- [`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
  drills down from a site or participant to its participants or visits
  and attributes.
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws site
  and participant funnels, attribute funnels, participant trajectories,
  cumulative counts with expected values, and alluvial plots of
  categorical attributes.

### Models

- [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
  fits a feed-forward
  ([`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
  or LSTM
  ([`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
  autoencoder, optionally as an ensemble of runs;
  [`predict()`](https://rdrr.io/r/stats/predict.html) returns expected
  values on the data scale and
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
  scores them with
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).
- Losses per data type: Huber or squared error, Poisson for counts,
  binary cross-entropy and cross-entropy over levels; overridable per
  attribute.
- Data preparation is learned from the training data and reused for new
  data; models use the days since the first and previous visit.
- Epochs and batch size are derived from the size of the data unless
  set.
- Training is regularized by default with weight decay and early
  stopping on held-out participants, followed by a refit on all
  participants.
- Optional leave-site-out cross-fitting
  (`autoencoder(cross_fit = TRUE)`): every site is scored by a model
  that was not trained on it, with training stopped by the
  one-standard-error rule.

### Documentation

- Vignettes on funnel scoring, empirical quantile scoring, categorical
  attributes, model training and the overall workflow.
- Whether the autoencoders detect anomalies better than simple
  baselines, such as the study mean at each visit, has not been shown
  yet.
