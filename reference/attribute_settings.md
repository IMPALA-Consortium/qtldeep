# Attribute settings for modelling and scoring

Shows how every attribute will be transformed, trained and scored before
a model is fitted. The data type of an attribute follows from its column
and `types`; it sets the defaults, which `transform`, `residuals` and
`loss` override per attribute.
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md),
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
resolve the settings the same way and print them.

## Usage

``` r
attribute_settings(
  data,
  attributes,
  types = NULL,
  transform = NULL,
  residuals = NULL,
  loss = NULL
)
```

## Arguments

- data:

  Data frame with the attribute columns.

- attributes:

  Character vector of attribute columns.

- types:

  Optional data types named by attribute, see section Data types and
  defaults.

- transform, residuals:

  Optional overrides named by attribute, see section Overrides.

- loss:

  Optional training loss overrides: one loss for all numeric and ordinal
  attributes, or a vector named by attribute.

## Value

A data frame with one row per attribute: `attribute`, `type`,
`transform`, `loss`, `residuals` and `overridden`, the settings that
differ from the defaults of the type.

## Data types and defaults

|  |  |  |  |  |
|----|----|----|----|----|
| type | column | transform | loss | residuals |
| `"continuous"` | numeric (default) | `"none"` | `"huber"` | `"sd"` |
| `"skewed"` | numeric, positive | `"log"` | `"huber"` | `"sd"` |
| `"count"` | numeric, events per visit | `"none"` | `"poisson"` | `"poisson"` |
| `"cumulative_count"` | numeric, events up to each visit | `"none"` | `"huber"` | `"sd"` |
| `"ordinal"` | ordered factor | `"rank"` | `"huber"` | `"sd"` |
| `"binary"` | logical, or 2 levels | `"indicator"` | `"bce"` | `"brier"` |
| `"nominal"` | factor or character, more levels | `"indicator"` | `"cross_entropy"` | `"brier"` |

Categorical types follow from the column; an ordered factor typed
`"binary"` or `"nominal"` is treated as unordered. Numeric codes of
categories must be converted to factors.

## Overrides

Numeric attributes accept

- `transform`: `"none"`, `"log"` (`log(x + offset)`) or `"sqrt"`;

- `loss`: `"huber"`, `"mse"` (squared error) or `"poisson"` (log link;
  predictions are expected counts);

- `residuals`: `"sd"` (difference divided by the standard deviation of
  the observed values), `"poisson"` (difference divided by the square
  root of the expected count) or `"deviance"` (signed square root of the
  Poisson deviance).

Ordinal attributes accept the loss `"mse"`; binary attributes the
residuals `"pearson"` (difference divided by `sqrt(p * (1 - p))`). The
Poisson loss and residuals need `transform = "none"` and non-negative
values. Other combinations are rejected.

## Examples

``` r
sim <- simulate_trial(n_sites = 4, subjects_per_site = 3, n_visits = 3,
                      counts = "per_visit", seed = 1)
attribute_settings(sim$data, sim$attributes$name,
                   types = c(count1 = "count"))
#>   attribute       type transform    loss residuals overridden
#> 1     cont1 continuous      none   huber        sd           
#> 2     cont2 continuous      none   huber        sd           
#> 3     cont3 continuous      none   huber        sd           
#> 4     cont4 continuous      none   huber        sd           
#> 5    count1      count      none poisson   poisson           
#> 6      bin1     binary indicator     bce     brier           

# score counts on the square-root scale instead
attribute_settings(sim$data, sim$attributes$name,
                   types = c(count1 = "count"),
                   transform = c(count1 = "sqrt"),
                   residuals = c(count1 = "sd"),
                   loss = c(count1 = "huber"))
#>   attribute       type transform  loss residuals                 overridden
#> 1     cont1 continuous      none huber        sd                           
#> 2     cont2 continuous      none huber        sd                           
#> 3     cont3 continuous      none huber        sd                           
#> 4     cont4 continuous      none huber        sd                           
#> 5    count1      count      sqrt huber        sd transform, loss, residuals
#> 6      bin1     binary indicator   bce     brier                           
```
