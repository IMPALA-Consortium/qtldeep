# Zero-pad a list of sequences into an array

Zero-pad a list of sequences into an array

## Usage

``` r
pad_list(seqs, max_len = NULL)
```

## Arguments

- seqs:

  List of per-subject matrices (visits x attributes).

- max_len:

  Optional target length; longer sequences are truncated.

## Value

A list with `array` (N x T x p), `mask` (N x T) and `lengths`.
