# 0018. Model settings derived from data size

Date: 2026-12-11

## Status

Accepted

## Context

Trials differ widely in size, from a few dozen to thousands of
participants. Several model settings only work well for a certain amount
of data. Models are trained in passes over the data, each split into
batches; every batch updates the model once. With a fixed batch size and a
fixed number of passes, the number of updates and the noise of each update
depend on the size of the trial: small trials get few, noisy updates and
large trials many, slow ones. Other settings, such as the share of data
held out for validation, depend on data size as well.

With fixed defaults, users must know how to adjust these settings to their
data, which most cannot judge. Settings tuned for one trial do not carry
over to a trial of another size.

## Decision

We will derive model settings that depend on the size of the data from the
training data, so users do not need to choose them.

- Every setting whose suitable value depends on data size is derived from
  the training data unless the user sets it.
- Values set by the user are kept unchanged.
- The values used are recorded with the fitted model and shown, marked as
  derived from the data.
- Each derivation is a simple rule with lower and upper limits.

The current rules use the number of training units $n$: participants for
sequence models, visits for per-visit models.

- **Batch size** $b$: about 30 batches per pass, so each pass gives
  several updates and each batch still averages over enough units:

  $$b = \min\left(b_{\max}, \max\left(b_{\min},
  \operatorname{round}(n / 30)\right)\right)$$

  with $b_{\min} = 8$, $b_{\max} = 128$ for sequence models and
  $b_{\min} = 32$, $b_{\max} = 512$ for per-visit models.
- **Number of passes** $e$: about 3,000 updates in total, so training
  effort is about the same for every trial size:

  $$e = \min\left(300, \max\left(20,
  \left\lceil 3000 / \lceil n / b \rceil \right\rceil\right)\right)$$

Settings added later, such as the share of data held out for validation,
follow the same decision.

## Consequences

- Users get sensible settings without knowing the size of their data in
  batches, and settings objects stay independent of the data.
- The total training effort is about the same for every trial size; small
  trials train for more passes, large trials for fewer.
- Results remain reproducible, since the values used are recorded.
- Training time grows with trial size up to the upper limits.
- Fitted models differ from models trained with the previous fixed
  defaults.
- The targets and limits are starting values, to be revisited with
  benchmarks and once training can stop early on held-out data, which
  turns the number of passes into an upper limit.
