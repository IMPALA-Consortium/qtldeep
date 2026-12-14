# Model tuning

[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
hold the settings that control how a model is trained. Most have
defaults that suit any trial; some depend on the size of the data and
are derived from it when the model is fitted. This vignette shows which
settings are chosen for you, how to inspect them and how to override
them.

## 1. A trial

``` r

sim <- simulate_trial(n_sites = 10, subjects_per_site = 10, n_visits = 6,
                      seed = 1)
trial <- sim$data
attrs <- sim$attributes$name
types <- setNames(sim$attributes$type, sim$attributes$name)
```

## 2. Settings derived from data size

A model is trained in epochs, passes over the data, each split into
batches; every batch updates the model once. With a fixed batch size and
number of epochs, a small trial gets few, noisy updates and a large
trial many, slow ones. `epochs` and `batch_size` are therefore `NULL` by
default and derived from the number of training units $`n`$,
participants for
[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and visits for
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md):

- the batch size is $`n / 30`$ rounded, within 8 to 128 participants
  ([`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
  or 32 to 512 visits
  ([`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)),
  so each epoch has about 30 batches;
- the number of epochs gives about 3,000 updates in total, within 20 to
  300. 

| Participants | Batch size | Batches per epoch | Epochs |
|-------------:|-----------:|------------------:|-------:|
|           40 |          8 |                 5 |    300 |
|          480 |         16 |                30 |    100 |
|        6,000 |        128 |                47 |     64 |

Before fitting, the settings are not known yet:

``` r

lstm()
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: NULL
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 1e-04
#>   validation: NULL
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
```

[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
derives them when it fits the model, here at most 231 epochs of 8
participants for 100 participants; the printed model shows them:

``` r

m <- autoencoder(trial, time = "day", attributes = attrs, types = types,
                 seed = 1, verbose = FALSE)
m
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 21 of max 231 | refit 
#>    attribute             type transform  loss residuals
#>        cont1       continuous      none huber        sd
#>        cont2       continuous      none huber        sd
#>        cont3       continuous      none huber        sd
#>        cont4       continuous      none huber        sd
#>       count1 cumulative_count      none huber        sd
#>         bin1           binary indicator   bce     brier
#>   data: Reference to `trial` (600 rows, 10 columns)
```

The fitted model keeps the settings it was trained with, marking the
derived ones:

``` r

m$model
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: 231 (derived)
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: 8 (derived)
#>   weight_decay: 1e-04
#>   validation: 0.2 (derived)
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
```

## 3. Regularization

A model trained for too long adapts to single participants and sites,
including the anomalies it should find, and hides them in the residuals.
Training is therefore regularized by default.

**Weight decay** shrinks the weights a little at every update
(`weight_decay = 1e-4`), so the model prefers simple patterns.

**Early stopping** holds out a share of the participants (`validation`),
drawn within sites and never split. After every epoch, the loss on their
observed values is computed. Improvements smaller than `tolerance`
(default 3%) do not count: training stops once the loss has not fallen
by more than that for `patience` epochs (default 10), and keeps the
weights of the earliest epoch within 3% of the lowest loss, close to the
elbow of the curve rather than at a minimum that is only marginally
lower. `epochs` is then only an upper limit. Left `NULL`, `validation`
holds out 10% of the participants, at least 20 and at most 200, and no
one below 40 participants; here 20 of the 100 participants.

The plot shows the loss per epoch on the training participants (solid)
and on the held-out participants (dashed), with the best epoch dotted:

``` r

plot(m)
```

![](model-tuning_files/figure-html/plot-training-1.png)

The loss on the held-out participants levels off after about 20 epochs.
The best epoch is 21, the first within 3% of the lowest loss, and
training stopped ten epochs later, at epoch 31 of at most 231; training
further would only fit the training participants more closely.

**Tolerance.** With `tolerance = 0`, every improvement counts, however
small, and the best epoch is the one with the lowest loss:

``` r

m_strict <- autoencoder(trial, time = "day", attributes = attrs,
                        types = types, model = lstm(tolerance = 0),
                        seed = 1, verbose = FALSE)
best_epochs <- c(
  default = m$models[[1]]$training$best_epoch,
  strict = m_strict$models[[1]]$training$best_epoch
)
best_epochs
#> default  strict 
#>      21      37
plot(m_strict)
```

![](model-tuning_files/figure-html/tolerance-1.png)

Without tolerance, the tiny improvements on the flat part of the curve
keep training going until epoch 47, and the best epoch moves from 21 to
37 for a loss that is less than 3% lower. Those extra epochs mostly fit
the training participants more closely, which is what early stopping is
meant to prevent.

**Refit.** The held-out participants are still scored, but the
early-stopped model has not seen them. By default (`refit = TRUE`), the
model is therefore trained again on all participants for the best number
of epochs. `refit = FALSE` keeps the early-stopped model and saves this
second training:

``` r

m_no_refit <- autoencoder(trial, time = "day", attributes = attrs,
                          types = types, model = lstm(refit = FALSE),
                          seed = 1, verbose = FALSE)
m_no_refit
#> qtldeep autoencoder
#>   model: lstm | runs: 1 | Huber delta: 1 
#>   training: epochs 231 (derived) | batch size 8 (derived) 
#>   regularization: weight decay 1e-04 | held out 20 participants | best epoch 21 of max 231 
#>    attribute             type transform  loss residuals
#>        cont1       continuous      none huber        sd
#>        cont2       continuous      none huber        sd
#>        cont3       continuous      none huber        sd
#>        cont4       continuous      none huber        sd
#>       count1 cumulative_count      none huber        sd
#>         bin1           binary indicator   bce     brier
#>   data: Reference to `trial` (600 rows, 10 columns)
```

## 4. Overriding settings

Values you set are kept as they are. Fewer epochs, for example, shorten
training at the cost of a less trained model; the batch size is still
derived:

``` r

lstm(epochs = 20L)
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: 20
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 1e-04
#>   validation: NULL
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
```

`weight_decay = 0` and `validation = 0` turn regularization off:

``` r

lstm(weight_decay = 0, validation = 0)
#> lstm settings
#>   latent_dim: 16
#>   hidden_dim: 32
#>   n_layers: 1
#>   epochs: NULL
#>   lr: 0.001
#>   dropout: 0.2
#>   batch_size: NULL
#>   weight_decay: 0
#>   validation: 0
#>   patience: 10
#>   tolerance: 0.03
#>   refit: TRUE
#>   loss: NULL
#>   huber_delta: 1
#>   reverse: TRUE
#>   aux_outcome: NULL
#>   aux_weight: 0.5
#>   device: cpu
```
