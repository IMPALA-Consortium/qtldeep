# 0019. Regularization of model training

Date: 2026-12-11

## Status

Accepted

## Context

Models trained for a fixed number of passes without any penalty on their
weights adapt to the patterns of single participants and sites, including
the anomalies the system should detect. A model that reproduces an anomaly
hides it in the residuals. How much training is enough depends on the data
and cannot be known in advance: too many passes let the model memorize,
too few leave it underfitted. The reference method mentions regularization
but leaves it to the user, who usually cannot judge it.

## Decision

We will regularize model training by default, with methods that need no
tuning by users.

- Each method has a default that suits any trial; users may change it or
  turn it off.
- Methods that hold out data hold out whole participants, never single
  visits, drawn within sites so that each site contributes about the same
  share.
- What the methods did during training is recorded with the fitted model
  and shown.

Current methods:

- **Weight decay:** weights are penalized by decoupled weight decay with a
  default strength of $10^{-4}$, the same for every trial size.
- **Early stopping:** a share of participants is held out for validation:
  10% of the $n$ participants, at least 20 and at most 200; below 40
  participants no one is held out and training runs for the full number
  of passes. Sites with one participant stay in training. After every
  pass, the loss on the observed values of the held-out participants is
  computed. Only a decrease by more than a small relative tolerance counts
  as an improvement. Training stops when there has been no improvement
  for a number of passes, and the weights of the earliest pass whose loss
  is within the tolerance of the lowest loss are kept, close to the elbow
  of the loss curve rather than at a minimum that is only marginally
  lower; the number of passes becomes an upper limit. By default, the
  model is then trained again on all participants for that number of
  passes, so every participant is scored by a model trained on them;
  users may keep the early-stopped model instead.

Methods added later, such as training on randomly hidden values, follow
the same decision.

## Consequences

- Models are less likely to learn single participants and sites,
  including anomalies.
- Users no longer need to choose how long to train; training adapts to
  the data, and its progress on held-out participants can be inspected.
- Training time depends on where training stops; early stopping itself
  usually shortens training, and only training again on all participants
  adds substantial cost:

  | Part | Cost compared with training for all passes |
  |---|---|
  | Weight decay | none |
  | Loss on held-out participants | small: one forward pass over about 10% of participants per pass, roughly 5–10% |
  | Early stopping | saves time: stops a number of passes after the best pass |
  | Training again on all participants | an additional training of the best number of passes |

  With an upper limit of $E$ passes, best pass $b$ and $p$ passes without
  improvement before stopping, training takes about $(b + p) + b$ passes
  with training again on all participants, against $E$ without
  regularization. If training stops early, for example $E = 97$, $b = 40$
  and $p = 10$, this gives $50 + 40 = 90$ passes, about as long as
  without regularization. If it stops late, $b \approx E$, it takes about
  $2E$ passes, roughly twice as long. Without training again, it takes at
  most $E + p$ passes, usually fewer than $E$. Weight decay and early
  stopping can therefore be defaults without much cost.
- The early-stopped model avoids training again but scores held-out
  participants with a model that has not seen them.
- Small trials train without early stopping.
- Results depend on the random split of participants; it is reproducible
  from the seed.
- Fitted models differ from models trained without regularization.
