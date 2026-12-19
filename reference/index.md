# Package index

## Data Synthesis

Generate synthetic datasets using various methods.

- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  : Generate synthetic data from a real dataset

## Validation & Utility

Validate synthetic data quality and assess statistical utility.

- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  : Validate synthetic data quality
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  : Downstream model fidelity test

## Disclosure Diagnostics

Heuristic diagnostics of how close the synthetic records are to the real
ones, and disclosure measures for chosen keys. Neither estimates the
probability that a person can be re-identified.

- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  : Compute privacy risk metrics
- [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  : Disclosure measures for chosen keys and a target

## Method Comparison

Compare multiple synthesis approaches.

- [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  : Compare multiple synthesis methods
