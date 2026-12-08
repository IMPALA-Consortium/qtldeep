# Prepare per-subject visit sequences

Converts long-format clinical trial data (one row per visit) into
per-subject numeric matrices suitable for sequence models. Attributes
are optionally z-score normalized using pooled means and standard
deviations (the scaling parameters are stored so that residuals can be
computed in a consistent space), and sequences of unequal length are
zero-padded with an accompanying mask.

## Usage

``` r
prep_sequences(
  data,
  site_id = "site_id",
  subject_id = "subject_id",
  visit = "visit",
  attributes = NULL,
  normalize = TRUE,
  pad = TRUE,
  max_len = NULL
)
```

## Arguments

- data:

  A data frame in long format with one row per visit.

- site_id, subject_id, visit:

  Names of the site, subject and visit (ordering) columns.

- attributes:

  Character vector of numeric attribute columns; defaults to all numeric
  columns other than the identifier columns.

- normalize:

  Logical; z-score normalize attributes.

- pad:

  Logical; pad sequences to a common length.

- max_len:

  Optional target sequence length; sequences longer than this are
  truncated, shorter ones padded. Defaults to the longest observed
  sequence.

## Value

An object of class `qtldeep_seqs`: a list with `x` (list of per-subject
normalized matrices), `array` (padded N x T x p array), `mask` (N x T
indicator of real visits), `lengths`, `ids` (per-sequence site and
subject), `center`, `scale` and `attributes`.
