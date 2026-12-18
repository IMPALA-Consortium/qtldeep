# 0020. Leave-site-out cross-fitting

Date: 2026-12-14

## Status

Accepted

## Context

A model trained on all sites sees the data of every site it later scores.
It can learn a site's anomaly, such as under-reporting, and reproduce it,
so the anomaly disappears from the residuals. Holding out a share of
participants for early stopping (ADR-0019) limits training but does not
prevent this: the scored site still contributes to the model that scores
it. The fixed tolerance of that early stopping also does not reflect how
noisy the loss on held-out data is.

## Decision

We will offer leave-site-out cross-fitting as an option.

- Sites are split into folds of about equal numbers of participants; each
  site belongs to one fold.
- One model per fold is trained on the sites of all other folds.
- Each site is predicted and scored by the model of its own fold, which
  has not seen it. New sites are predicted by the average of all models.
- The models are trained together, one pass at a time. After every pass,
  each participant's loss under the model that did not train on them is
  computed; their mean, and its standard error across participants, form
  the out-of-fold loss curve.
- Training stops when the mean loss has not fallen by more than one
  standard error for a number of passes. All models keep their weights of
  the earliest pass whose mean loss is within one standard error of the
  lowest, the one-standard-error rule.
- With cross-fitting, the left-out sites take the place of the held-out
  participants of ADR-0019 and the one-standard-error rule that of its
  tolerance; the models are not trained again on all participants.
  Without cross-fitting, ADR-0019 applies unchanged.
- The number of folds is derived from the number of sites: five, one site
  per fold below ten sites, and no cross-fitting below four sites.
- The folds, the loss curve, its standard error and the chosen pass are
  recorded with the fitted model.

## Consequences

- No site is scored by a model trained on its own data, so site-level
  anomalies cannot be learned away.
- The number of passes is chosen with a margin measured from the data
  rather than a fixed tolerance.
- Training takes about as many times longer as there are folds; there is
  no second training on all participants.
- Each model sees only part of the sites, so it fits the study somewhat
  less closely than a model trained on all sites.
- Predictions for new data depend on whether a site was seen in training.
- Results depend on the random assignment of sites to folds; it is
  reproducible from the seed.
