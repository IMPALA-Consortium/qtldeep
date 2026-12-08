# qtldeep: Assumption-Agnostic Deep Learning for Holistic Clinical Trial Monitoring

Implements an assumption-agnostic, non-parametric, hierarchical
anomaly-detection framework for centralized clinical trial monitoring.
Visit-level deviation scores are computed from discrepancies between
observed values and reconstructions produced by a feed-forward
autoencoder or a long short-term memory (LSTM) autoencoder (via
'torch'), then aggregated to patient and site levels. Site-level alerts
are triggered against validation-calibrated empirical quantile
thresholds that can be recalibrated as new data accrue. Supports quality
tolerance limit (QTL) surveillance, key risk indicator (KRI) monitoring,
and statistical data monitoring across all numeric data types without
distributional assumptions, following the risk-based monitoring paradigm
of ICH E6(R3).

## See also

Useful links:

- <https://github.com/IMPALA-Consortium/qtldeep>

- <https://impala-consortium.github.io/qtldeep/>

- Report bugs at <https://github.com/IMPALA-Consortium/qtldeep/issues>

## Author

**Maintainer**: qtldeep authors <authors@example.com>

Authors:

- qtldeep authors <authors@example.com>
