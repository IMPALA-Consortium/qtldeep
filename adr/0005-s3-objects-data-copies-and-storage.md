# 0005. S3 objects, data copies and storage

Date: 2026-12-04

## Status

Accepted

## Context

R objects that carry data-sized parts grow with the data. Within one R
session, a data frame kept unchanged inside an object is not copied, which
hides the cost until the object is modified, saved, sent to parallel
workers or shared. Objects that hold participant-level values also raise
data governance questions when they are shared. Clinical trials can have
millions of visits, and the data may live in a database rather than in
memory.

R modelling packages handle the data behind a fit in different ways:

| Approach | Example | Trade-off |
|---|---|---|
| Keep a copy of the data in the fit | standard linear and generalized linear model fits in R, caret | Simple, but objects grow with the data and carry raw values |
| Keep the call and re-evaluate it when needed | model updating in base R | No copy, but silently re-runs pipelines on possibly changed data |
| Keep the name of the data plus a summary; look it up when needed and fail if it is missing or changed | simaerep | No copy; missing or changed data is caught |
| Require the data as an explicit argument | prediction on new data, broom | Clearest, but more typing |
| Strip heavy parts after fitting | butcher | Cleanup after the fact |

The ecosystem treats data-sized parts in fitted objects as a known problem:
butcher exists only to remove them, and big-data variants of the standard
model fits avoid them. Derived per-visit values, such as residuals, are
real copies in any case.

Scoring results are kept, saved, shared in reports and compared across
models and over time. A result must still explain a signal down to the
visit, and some views, such as trajectories and cumulative counts, need
raw values.

## Decision

We will store what is needed to explain a signal, and reference the input
data instead of copying it.

- Results store summaries per site, participant and attribute, and the
  parameters learned during scoring, such as attribute scales and the
  weighting of attributes, so new data can be scored the same way.
- Results store the standardized signed residuals per visit. Inspection
  from site to visit and attribute therefore needs neither the data nor
  the predictions, and does not rerun a model.
- Results do not store raw data or predictions.
- Scoring results never store fitted models. A fitted model stores its
  models, the preprocessing parameters and a reference to its training
  data, so predictions can be reproduced on demand.
- The input data is referenced as simaerep does: by the name of the input
  object plus a fingerprint of its dimensions, columns and column sums.
  When a view needs raw values, the data is looked up by name in the
  calling environment and checked against the fingerprint; a missing name,
  an expression instead of a name, or changed data stops with a clear
  error. Users can pass the data explicitly instead.
- No environment is captured in a result, so saved results do not drag
  other objects along.

## Consequences

- Results contain no raw values and stay independent of the session they
  were created in.
- Changes to the referenced data are detected instead of silently producing
  wrong views.
- Residuals hold one value per visit and attribute, about the size of the
  scored part of the input data. Together with participant-level summaries,
  results are about twice the size of the input data. This is the accepted
  price for inspection without the data and without rerunning a model.
- Looking up data by name is a hidden input, which design guides warn
  against. It fails inside user functions unless the data is passed
  explicitly; the explicit override and clear errors keep this manageable.
- Views that need raw values or predictions require users to pass them,
  or the referenced data to be available.

## References

- simaerep, which references the input data by name and fingerprint
  instead of storing it: <https://github.com/openpharma/simaerep>
- butcher, which removes data-sized parts from fitted model objects:
  <https://butcher.tidymodels.org>
- broom: <https://broom.tidymodels.org>
- caret: <https://topepo.github.io/caret/>
- Wickham H. Advanced R, 2nd edition, chapter S3:
  <https://adv-r.hadley.nz/s3.html>
- Tidy design principles: <https://design.tidyverse.org>
