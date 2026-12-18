# 0014. Reconstruction losses by data type

Date: 2026-12-09

## Status

Accepted

## Context

Models learn normal trial behaviour by minimizing a reconstruction loss on
the observed values. With squared error, a single extreme value,
such as a data error or one of the anomalies the system should detect,
dominates the loss and pulls the model towards it. A model that learns to
reproduce an anomaly hides it in the residuals. Different data types also
call for different losses.

## Decision

We will choose the reconstruction loss of each attribute by its data type.

- Continuous and positive skewed attributes use the Huber loss on the
  standardized scale with a threshold of one standard deviation. Below the
  threshold it equals the squared error; above it, it grows linearly:

  $$\ell(e) = \begin{cases} e^2 & |e| \le \delta \\
  2\delta|e| - \delta^2 & |e| > \delta \end{cases}$$

- Users may choose the squared error for all or single attributes and may
  change the threshold.
- Each further data type uses a loss suited to its values.

## Consequences

- Extreme values and anomalies influence training less and remain visible
  in the residuals.
- Small errors are treated as with the squared error.
- Results differ from the reference method, which uses the squared error.
- The threshold is relative to the spread of each attribute.
- Scoring still squares residuals, so training and scoring weigh large
  errors differently.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
