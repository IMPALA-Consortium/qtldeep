# 0021. Input-only covariates

Date: 2026-12-18

## Status

Accepted

## Context

Rates of clinical events and other attributes depend on characteristics
of the participant and the site, such as country, region or age group. A
model that knows these characteristics can form a better expectation: a
site with many elderly participants, or in a country that reports a lot,
is then compared with an expectation that fits it. This should reduce false
positives and sharpen the detection of under- and over-reporting.

Such characteristics are not attributes. They are not monitored, and a
deviation in them is not a finding. If they were modelled as attributes,
they would be reconstructed, take part in the training loss and receive
scores. That would spend model capacity on them and distort visit deviation
scores. They should instead be inputs that condition the model, called
covariates below.

Three questions needed a decision: where in the model covariates enter, how
categorical covariates with many levels are handled, and how to protect
against covariates that identify a site.

**Where covariates enter.** An autoencoder has an encoder, which compresses
a participant's visits into a short code of a few numbers, and a decoder,
which produces the expected values per visit from that code and time.
Covariates can enter in three places:

- **A, encoder only.** Covariates are additional input next to the
  observed values and can reach the expected values only through the code.
  The encoder already sees the observed values, which are far more
  informative for the reconstruction than a country. The model therefore
  has little reason to use the covariates, and they must share the small
  code with everything else. The expected benefit is small.
- **B, encoder and decoder.** This is the usual design of a conditional
  autoencoder. The decoder gets the covariates directly at every visit and
  can learn a baseline per covariate pattern; the code describes how a
  participant differs from that baseline.
- **C, decoder only.** The encoder summarizes the observed data only; the
  decoder adjusts the expected values with the covariates. The code spends
  no capacity on covariates. The encoder cannot use covariates to interpret
  the observed values, for example that many events are usual in a
  country; this is a small loss compared with B.

The risk that a covariate identifies a site comes from the direct path from
the covariates to the expected values. B and C both have that path and
carry about the same risk. The encoder path adds little risk, since the
code can pick up a site's level from the observed data in every option.
The direct path is both what makes covariates useful and what carries the
risk.

**Categorical covariates with many levels.** A nominal covariate with k
levels enters as k indicator columns. Compared with a nominal attribute
with k levels (ADR-0016), it adds no output columns, no loss terms and no
observation indicators, and it widens only the decoder input. The cost in
computing time is small. The real cost is statistical:

- each level has its own weights, learned only from participants with that
  level, so rare levels give noisy weights; weight decay (ADR-0019) pulls
  them towards the average participant, which acts as mild pooling;
- a level found at a single site works as a site identifier. The model
  then learns that site's level of the attribute, including its under- or
  over-reporting, and the anomaly disappears from the residuals. Levels at
  only a few sites carry a weaker form of this risk.

A fixed limit on the number of levels, as for nominal attributes, does not
address either cost: it rejects country with 40 well-populated levels but
accepts a covariate with 5 levels of which one occurs at a single site.
Embeddings would reduce the number of weights for many levels, but add
complexity that pays off only beyond about 50 levels.

For nominal attributes the same costs matter less, and the limit there
serves another purpose:

- An attribute is the target, not the explanation. A level found at a
  single site does not hide that site's anomaly; a site that uses a
  category no other site uses is itself a finding, and scoring should
  show it. A check on sites would treat a signal as a data problem.
- A rare attribute level has a poorly estimated probability, but it
  weighs little in the loss and in the visit deviation score, which count
  each attribute once.
- Levels of an attribute are expensive in another way: each level widens
  the input and the output of the model and enters the loss. The limit on nominal attributes mainly guards against columns
  that are identifiers or free text being modelled by mistake with
  hundreds of levels. Covariates with many levels cost far less, and
  such columns are caught by the level checks below instead.

## Decision

We will support covariates: characteristics of a participant that are
input to the model and condition its expected values, but are never
reconstructed, never part of the training loss and never scored.

**Where covariates enter**

- Covariates enter the decoder only (option C). The decoder receives them
  next to the code and, for sequence models, next to time at every visit.
- The encoder is unchanged and sees the observed values only.
- Outputs, predictions, residuals and scores cover attributes only; the
  presence of covariates does not change their shape.

**Data**

- A covariate is constant within each participant and has no missing
  values. Data that violate this are rejected with an error.
- A column is either an attribute or a covariate, never both, and is
  neither a key nor the time column.
- Covariates are encoded like attributes of the same kind (ADR-0016):
  binary covariates as 0 and 1, ordinal covariates by rank, numeric and
  ordinal covariates standardized with values from the training data.
- Nominal covariates get one indicator per level, with no limit on the
  number of levels.

**Predictions and new data**

- A model fitted with covariates needs the same covariates in every data
  set it predicts or scores. Missing covariate columns are an error; the
  same data checks apply as in training.
- Encoding uses the levels, centers and scales stored at fitting; new data
  never change them.
- Levels are fixed when a model is fitted. A level in new data that was
  not seen in training gives one warning that lists all such levels. Its
  indicators are all zero, so the decoder receives no covariate effect for
  that covariate and predicts as for an average participant.
- A new level is therefore not an error: a trial may open sites in new
  countries after the model was fitted, and these participants still get
  predictions and scores, without the benefit of the covariate.
- Numeric covariate values outside the training range are accepted
  without a check; the model extrapolates.

**Checks on levels**

When a model is fitted, the levels of every categorical covariate,
binary, ordinal and nominal, are checked on the training data:

| Situation | Response |
|---|---|
| A level occurs at a single site | error |
| A level occurs at fewer than $s_{\min}$ sites | warning |
| A level has fewer than $n_{\min}$ participants | warning |

- An error names the levels and their site and suggests merging rare
  levels or using a coarser grouping, such as region instead of country.
- Each warning lists all affected levels in one message.
- The checks run on training data only. New data may legitimately contain
  few or unseen levels.
- Numeric covariates are not checked. A numeric value that is constant per
  site can identify a site as well, but this cannot be detected reliably;
  the risk is documented for users.

The thresholds are starting values, currently $s_{\min} = 3$ sites and
$n_{\min} = 10$ participants. They may be changed, for example after
benchmarks, without a new ADR. The error for a level at a single site is
part of the decision.

## Consequences

- Expected values can follow known differences between countries, regions
  or age groups, so sites are compared with a fitting expectation.
- No model capacity or loss is spent on covariates, and they do not distort
  visit deviation scores. Predictions and scores look the same with and
  without covariates.
- Covariates that identify a site, fully or nearly, can absorb that site's
  anomaly. The level checks catch this for categorical covariates; for
  numeric covariates it remains the user's responsibility.
- Users must group rare levels themselves; a level at a single site stops
  model fitting.
- Covariates that change over time, such as concomitant treatment, are not
  supported.
- The encoder cannot use covariates to interpret the observed values; this
  can be revisited with option B if benchmarks show a benefit.
- With leave-site-out cross-fitting (ADR-0020), a level that occurs only at
  held-out sites gets no training data and behaves like an unseen level.
- A regression of the attributes on time and covariates, whose predictions
  are scored like any model's (ADR-0002), is a natural baseline to show
  whether covariates in the autoencoder add value.
- Many levels widen the decoder input and add weights; computing time
  grows only slightly.
