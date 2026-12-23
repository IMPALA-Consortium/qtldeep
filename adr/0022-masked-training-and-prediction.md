# 0022. Masked training and prediction

Date: 2026-12-23

## Status

Draft

## Context

An autoencoder predicts each value from inputs that include that same
value. A value that is wrong but plausible is copied to the output and
leaves no residual, even when it contradicts the participant's other
attributes or the participant's own history. Examples are values swapped
between participants at a visit, a participant's visits permuted, values
drawn from the study distribution and the first value repeated at later
visits. Such values stay undetected, and the model detects these sites no
better than the mean at each visit; only values far enough off to be
implausible stand out. A model that sees several attributes and the
course over time should detect values that break the relation between
attributes or the course of a participant; copying the value prevents
it.

Leave-site-out cross-fitting (ADR-0020) does not help: it keeps a site out
of training, but the site's own values are still input when it is
predicted.

The remedy is to mask values in the input and to train the model to
predict them from what remains, as in denoising and masked autoencoders.
This raises several choices.

**What is masked.** Two units serve different anomalies:

- an attribute at all visits of a participant: the model must predict it
  from the other attributes, characteristics of the participant (ADR-0021)
  and time, which reveals values that contradict the other attributes;
- single values: the participant's other visits of the attribute and the
  other attributes at the same visit stay unmasked, which reveals values
  that contradict the participant's history or the other attributes.

A feed-forward model reads each visit on its own and has no history, so
for it both units are the same.

**Training and prediction.** Masking could be set separately for training
and for prediction. A model trained to predict single masked values has
never learned to do without an attribute entirely, and the reverse; a
model trained without masking has never seen masked inputs. Mismatched
settings give poor predictions that look like anomalies. Tying the masking
to the model avoids this, at the price that comparing masked and unmasked
prediction requires two models.

**Prediction without chance.** Masking values at random during prediction
would make scores depend on the draw. Predicting each value in its own
pass would cost one pass per visit and attribute.

**Loss.** Including the unmasked values in the loss, even with a small
weight, rewards copying them again.

**Sequence models.** The decoder of a sequence model reconstructs every
visit from one latent code per participant. A masked value must then be
predicted from the unmasked values of its visit, which reach the decoder
only through that compressed code; the model barely learns the relation
between attributes at a visit. Masked autoencoders therefore pass the
unmasked parts to the decoder as well. Since the masked value is masked
there too, this does not reopen copying.

## Decision

We will offer masked training and prediction as a property of the model.

**Setting**

- Masking is optional. A model masks either whole attributes or single
  values. Feed-forward models offer attribute masking only.
- The mode and the share of masked units are set when the model is
  specified, recorded with the fitted model and shown with it.
- Prediction and scoring always use the mode of the model's training;
  there is no separate setting for prediction.

**Masking**

- The unit is the attribute; all indicators of a nominal attribute
  (ADR-0016) are masked together.
- A masked value is treated like a missing value (ADR-0012): it is
  replaced by the fill value and marked as not observed.
- With masking, the decoder of a sequence model receives at every visit
  the masked input of that visit next to the latent code. Encoder and
  decoder receive the same masked input. Without masking, the decoder
  receives the latent code only, so that the model cannot copy.
- Masking attributes masks an attribute at all visits of a participant.
  Masking values masks single values. At least one attribute of every
  participant stays unmasked.

**Training**

- In every batch, a share of the units is masked at random.
- The loss covers the masked observed values, and only those.

**Prediction**

- Every value is predicted exactly once while masked, in a fixed number
  of passes whose predictions are combined into one prediction per value.
- Masking attributes uses one pass per attribute; each pass masks one
  attribute for all participants and keeps only its predictions.
- Masking values uses $K = \lceil 1 / s \rceil$ passes for a share $s$ of
  masked units. The value at visit $v$ of attribute $a$ is masked in pass

  $$\left((v - 1) + (a - 1)\right) \bmod K + 1,$$

  so each pass masks about the share $s$, never a whole visit or a whole
  attribute of a participant.
- Missing values are masked in every pass; their prediction comes from the
  pass they are assigned to.
- The loss on held-out participants for early stopping (ADR-0019) and the
  out-of-fold loss of cross-fitting (ADR-0020) use the same passes.
- Residuals and scoring are unchanged (ADR-0002); only the predictions
  differ.

## Consequences

- Values that contradict the other attributes or the participant's
  history leave residuals, so anomalies such as swapped, permuted or
  repeated values become detectable.
- Characteristics of the participant (ADR-0021) and the other attributes
  gain weight in the predictions, since the predicted value itself is not
  available. Predictions of missing values improve as well.
- Masking and cross-fitting address different causes and can be combined:
  cross-fitting keeps sites out of training, masking keeps values out of
  the input.
- Prediction takes as many passes as attributes, or $\lceil 1 / s \rceil$
  passes; training loss covers fewer values per batch and may need more
  passes over the data.
- Predictions with masking are less close to the observed values than
  without, also at normal sites; scores are relative to that larger
  spread.
- An anomaly that agrees with everything unmasked, such as values drawn
  from the study distribution for an attribute unrelated to the others and
  without a course over time, stays undetectable.
- A masked cumulative count is bounded by its neighbouring visits; this
  reveals implausible jumps but not under-reporting that is consistent
  over a whole site.
- Comparing predictions with and without masking requires two fitted
  models.

