# Hold out participants within sites

Draws about a `share` of the participants of every site by systematic
sampling with a random start, so each site contributes about the same
share. Sites with one participant stay in training.

## Usage

``` r
split_participants(site_id, share)
```

## Arguments

- site_id:

  Site of every participant.

- share:

  Share of participants to hold out, below 1.

## Value

A logical vector, `TRUE` for held-out participants.
