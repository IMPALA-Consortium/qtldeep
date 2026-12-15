```{r clindata-load, child = "_clindata-load.md"}
```

## 2. Inject known anomalies

We add two kinds of site-level anomalies, so we know what should be found:

* **ALT shift:** ALT doubles at three sites. AST is left alone, so the usual
  ALT/AST correlation breaks.
* **AE under-reporting:** three larger sites report only 10% of their AEs.

ALT and AST are declared positive and skewed in `types`, so models and
scores use them on the log scale, where doubling is a shift of +0.69 at any
ALT level. AEs are counts per visit (`n_ae`, type `"count"`), modelled and
scored on their own scale with the Poisson loss and Poisson residuals.

```{r inject}
set.seed(2024)
lab_sites <- site_sizes |>
  filter(between(n_patients, 8, 30)) |>
  pull(site_id) |>
  sample(3)
ae_sites <- site_sizes |>
  filter(between(n_patients, 30, 70), !site_id %in% lab_sites) |>
  pull(site_id) |>
  sample(3)

trial <- trial |>
  mutate(
    alt = if_else(site_id %in% lab_sites, alt * 2, alt),
    n_ae = if_else(site_id %in% ae_sites, rbinom(n(), n_ae, 0.1), n_ae)
  )

truth <- tibble(
  site_id = c(lab_sites, ae_sites),
  anomaly = rep(c("ALT shift", "AE under-reporting"), each = 3),
  attribute = rep(c("alt", "n_ae"), each = 3)
) |>
  left_join(site_sizes, by = "site_id")
truth
```

AEs are a reporting risk only on the low side, so the AE attribute gets
`direction = "under"`; labs are two-sided.

```{r directions}
directions <- c("two-sided", "two-sided", "two-sided", "under")
```
