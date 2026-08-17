# Assumption-Agnostic Deep Learning for Clinical Trial Monitoring

*A summary of the method proposed by Yin, Wu and Lin*

## The problem

Modern clinical trials generate streams of heterogeneous, longitudinal data —
labs, adverse events, vitals, vendor feeds, wearables — spread across
hundreds of sites. Risk-based monitoring (RBM), anchored in ICH E6(R3), asks
sponsors to watch this data continuously and detect *systematic* problems
early: a site under-reporting adverse events, a gradual drift in a key lab
value, a coordinated shift across several metrics. The flagship tool is the
quality tolerance limit (QTL): a predefined threshold on a critical variable
whose breach signals possible systemic error.

Existing surveillance techniques fall short in three ways. Control charts and
Bayesian models assume sites are identically distributed and rely on static
thresholds or historical priors that may not fit the current trial. The more
recent machine-learning framework QTL-ML automates hierarchical monitoring,
but only for Poisson counts and Bernoulli outcomes, treats each subject's
visits as independent, and monitors one endpoint at a time. Real trials are
messier: many numeric data types, strong within-subject temporal structure,
and anomalies that only appear when several variables move together.

## The idea in one sentence

Learn what "normal" looks like with a deep autoencoder, measure how far each
new observation deviates from that learned norm — with no distributional
assumptions anywhere — and roll those deviations up the trial hierarchy from
visit to patient to site, flagging sites whose aggregated deviation exceeds a
data-calibrated threshold.

## Component 1: hierarchical, non-parametric deviation scoring

The first component is a scoring scheme that turns reconstruction errors
into actionable site-level risk indices:

1. **Visit-level scores.** At each visit, take the residual vector between
   the observed attribute values and their model-reconstructed counterparts.
   Each attribute gets a declared risk direction — under-reporting,
   over-reporting, or two-sided — and a masking operator keeps only
   residuals pointing in the risky direction. The masked residuals are then
   combined in a weighted quadratic form (identity, inverse-variance, or
   Mahalanobis weighting), optionally focusing on the top-*k* largest
   contributions, yielding one scalar deviation score per visit. Nothing
   here assumes a distribution; the only requirement is finite variance.

2. **Patient-level aggregation.** Visit scores are aggregated within each
   patient with an operator chosen for the monitoring objective: the mean
   (equal weight per patient), the sum (total deviation burden, e.g.
   sustained under-reporting), the median (robustness), or the maximum (one
   catastrophic visit is enough).

3. **Site-level aggregation and flagging.** Patient scores are aggregated
   once more — mean for larger sites, trimmed mean for intermediate
   enrollment, median for very small sites — into a single site-level risk
   index. A site is flagged when its index exceeds a threshold computed as
   an upper-tail quantile of the empirical distribution of validation site
   scores. The tail probability itself can be tuned by cross-validation to
   optimize precision, recall, or F1, and the threshold is periodically
   recalibrated on a rolling window of adjudicated-clean data so the alarm
   level tracks the trial's evolving baseline.

Because the hierarchy is explicit, every alert can be traced back down:
which patients drive the site score, which visits drive those patients, and
which attributes — in which direction — drive those visits. Interpretability
is structural, not bolted on.

## Component 2: the LSTM autoencoder

The second component supplies the "expected normal" values. An autoencoder
compresses each multivariate input into a low-dimensional latent code and
reconstructs it; trained predominantly on nominal data, it reconstructs
typical patterns well and atypical ones poorly, so reconstruction error is a
natural anomaly signal. The authors use two variants:

- a **feed-forward autoencoder**, treating each visit independently, and
- an **LSTM autoencoder**, a sequence-to-sequence model in which an LSTM
  encoder ingests a patient's chronological visit vectors into a latent
  summary and an LSTM decoder reconstructs the whole trajectory (optionally
  in reverse order, optionally forecasting future visits, and optionally
  with a second head predicting an auxiliary outcome).

The LSTM variant is the key advance over per-visit models: it captures
within-subject temporal dependencies and joint cross-variable patterns —
gradual drifts, abrupt shifts, anomalous visit timing, coordinated changes
across domains — that are invisible to independent or univariate methods.
Training uses the appropriate reconstruction loss per variable type
(mean-squared error for continuous data, cross-entropy for binary, Poisson
or negative-binomial likelihoods for counts), with dropout and padding for
unequal visit counts.

## Why it matters

Coupling these components yields a monitoring framework that is:

- **Assumption-agnostic** — no Poisson/Bernoulli constraints, no priors, no
  inter-level mappings; any numeric field, including numerically encoded
  text and vendor data, can be monitored in the same pipeline;
- **Temporally aware** — within-subject dynamics are modeled explicitly;
- **Multivariate** — anomalies visible only as coordinated changes across
  metrics are caught because the whole joint profile is reconstructed;
- **Continuously calibrated** — thresholds update as data accrue, keeping
  detection performance stable throughout the study;
- **Operationally unified** — the same statistical logic covers QTL
  surveillance, key risk indicator (KRI) monitoring, and patient-level
  statistical data monitoring, from program down to participant level.

In simulations modeled on real trial structures and a supporting case study,
the framework improved anomaly signal discrimination, cut unnecessary
follow-up, and scaled well computationally — offering sponsors a practical
route to earlier hazard detection, better participant safety, and leaner
trial operations within the ICH E6(R3) risk-based monitoring paradigm.
