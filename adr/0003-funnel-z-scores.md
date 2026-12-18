# 0003. Funnel z-scores for deviation scores and signed residuals

Date: 2026-12-04

## Status

Accepted

## Context

Sites in a trial differ widely in size. The mean deviation of a small site
is noisy, so ranking sites by their mean or flagging them above one
empirical quantile mostly flags small sites. Thresholds calibrated on
training and validation data also depend on how the data is split.

A single deviation score per visit tells that something is unusual, but not
which attribute deviates or in which direction. Under-reporting and
over-reporting call for different actions.

## Decision

We will score sites and participants with funnel z-scores corrected for
overdispersion.

**Deviation score**

- Per visit, the deviation score is the weighted sum of squared
  standardized residuals. Each attribute has a direction (over, under or
  two-sided); residuals on the side that does not matter for that
  attribute are set to zero.
- Deviation scores are right-skewed and are transformed with
  $\log(1 + x)$ before aggregation.

**Weighting of attributes**

- By default, all attributes weigh equally: the deviation score is the sum
  of squared standardized residuals.
- Mahalanobis weighting with the inverse residual covariance is available
  as an option. It counts deviations that break correlations left in the
  residuals more, and is most useful for models that predict each attribute
  separately; reconstruction models leave residuals nearly uncorrelated.
- The reference method's weighting by marginal variances is not offered:
  after standardization it equals equal weighting.
- The deviation score always sums over all attributes. The reference
  method's option to average only the largest attribute contributions per
  visit is not used for funnel scores: dilution of a single deviating
  attribute among many is handled by the per-attribute funnels, and summing
  all attributes keeps low flags meaningful.
- The transformed scores are averaged per site and per participant. The
  exposure of a unit is its number of visits; the number of participants
  can be used instead.
- Aggregation is always the mean. The reference method's choice of
  aggregation functions (mean, median, sum or maximum per participant;
  mean, trimmed mean or median per site) is not used for funnel scores.

**Why the mean**

The funnel does not need normally distributed data; it needs an
approximately normal unit mean with a known standard error.

- The standard error of a mean, $\sigma/\sqrt{n}$, holds for any
  distribution, and by the central limit theorem the mean becomes
  approximately normal as $n$ grows. Medians, maxima and trimmed means have
  distribution-dependent standard errors; maxima also grow with $n$ and do
  not become normal.
- Deviation scores are sums of squares and strongly right-skewed. The
  $\log(1 + x)$ transform reduces the skew, so the normal approximation
  holds at smaller $n$.
- $\sigma/\sqrt{n}$ assumes independent units. Visits of the same
  participant are correlated, so with visits as exposure the effective $n$
  is smaller than the visit count. Participants as exposure come closer to
  independent units.

**Funnel z-score**

For a unit with mean $\bar x$ and exposure $n$, with study mean $\mu$ and
standard deviation $\sigma$:

$$z_0 = \frac{\bar x - \mu}{\sigma / \sqrt{n}}, \qquad
\phi = \frac{1}{K}\sum_{k=1}^{K} z_{0,k}^2, \qquad
z = \frac{z_0}{\sqrt{\phi}}$$

where $\phi$ is estimated across all $K$ units and absorbs overdispersion
between units.

- Units are flagged at fixed cut-offs of $\pm 2$ (warning) and $\pm 3$
  (alert), without calibration.
- The deviation funnel is two-sided. A high score means the model fits the
  unit worse than expected; a low score means it fits unusually well, which
  can indicate too little variability, copied or imputed values.

**Signed residuals per attribute**

- The same funnel is applied per attribute to the mean signed standardized
  residual of each site and participant.
- An attribute is flagged only on the side(s) given by its direction, so
  the sign separates under-reporting from over-reporting.

**Relation to the established funnel for counts and proportions**

The funnel used for key risk indicators in gsm.core is built for counts
and proportions, for example adverse events per visit or the share of
participants with a protocol deviation. It works out how much sites are
expected to vary from the study-wide rate itself: for counts the expected
spread equals the rate (Poisson), for proportions it is $p(1-p)$
(binomial).

- This only works when the study-wide rate is positive, and for
  proportions below one. With a study-wide rate of zero there is no
  expected spread, and a negative rate has no meaning. Single sites may
  still have a rate of zero.
- Our values are not counts. Transformed deviation scores are positive,
  but signed residuals are negative or positive and average close to zero
  across the study. Their expected spread cannot be derived from their
  mean.
- We therefore measure the spread directly: $\sigma$ is the study-wide
  standard deviation of the visit (or participant) values. This works for
  any numbers, including negative ones.
- Where both methods apply, they give the same z-scores and the same
  funnel limits. The two spread estimates differ by one factor that is the
  same for every site, and the overdispersion correction divides that
  factor out. Only the reported overdispersion factor $\phi$ differs.

## Consequences

- Sites of different size are comparable on one scale, and small sites are
  not over-flagged.
- No training and validation split is needed to set thresholds.
- Signed attribute scores explain which attribute drives a site signal and
  in which direction.
- Scores agree with the established count and proportion funnel wherever
  that method applies, so results can be checked against it. Unlike that
  method, the funnel also works for signed values that are negative or
  average zero.
- The overdispersion factor is not comparable between the two methods;
  only z-scores and limits are.
- Flags are per site and per attribute, without multiplicity adjustment.
- $\phi$ is estimated from all units, including anomalous ones.
  Strong anomalies inflate $\phi$ slightly and shrink all z-scores.
- The normal approximation is weakest for very small units. Transformed
  scores are bounded at zero with a long right tail, so for small units the
  upper limits are too narrow and the lower limits too wide. Low flags on
  the deviation score need mid-size or large sites.
- Correlated visits within participants make visit-based limits too
  narrow. $\phi$ absorbs this only as one factor shared by all units.
- Fixing the aggregation to the mean gives up flexibility. Robust or
  extreme-value aggregation, such as a median or a maximum, cannot be
  chosen, so a single extreme visit can still move a small unit; the
  $\log(1 + x)$ transform and $\phi$ only partly compensate.
- With visits as exposure, participants with many visits weigh more in
  their site's metric; participants as exposure weigh them equally at the
  cost of a smaller $n$.
- Equal weighting keeps per-attribute contributions non-negative and
  separable, so inspection can attribute a deviation to attributes.
  Mahalanobis contributions contain cross terms and can be negative, so
  attribute shares become approximate and scoring of only the largest
  contributions is not possible. The residual covariance is estimated from
  all visits, including anomalous ones, after direction masking, and can be
  nearly singular for highly correlated or sparse attributes.

## References

- Zink RC, Dmitrienko A, Dmitrienko A. Rethinking the clinically based
  thresholds of TransCelerate BioPharma for risk-based monitoring.
  Therapeutic Innovation & Regulatory Science. 2018;52(5):560-571.
  <https://doi.org/10.1177/2168479017738981>
- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
- Spiegelhalter DJ. Funnel plots for comparing institutional performance.
  Statistics in Medicine. 2005;24(8):1185-1202.
  <https://doi.org/10.1002/sim.1970>
- Spiegelhalter DJ. Handling over-dispersion of performance indicators.
  Quality and Safety in Health Care. 2005;14(5):347-351.
  <https://doi.org/10.1136/qshc.2005.013755>
- gsm.core: Good Statistical Monitoring core R package, normal
  approximation method for key risk indicators.
  <https://github.com/Gilead-Public/gsm.core>
