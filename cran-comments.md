## Submission

This is an update of syntheticdata from 0.1.0 to 0.1.2. Version 0.1.1
was not released on CRAN, so its changes are part of this update.

The Title and Description have changed: they now describe the privacy
and disclosure measures as heuristic diagnostics, not privacy
guarantees. The privacy diagnostics no longer report a model that could
not be fitted as low risk; such rows are NA and labelled "Not
estimated". The parametric method of `synthesize()` is now a Gaussian
copula for continuous, binary and ordinal columns, and the new
`disclosure_risk()` computes the identity and attribute disclosure
measures of Raab, Nowok and Dibben (2024). NEWS.md lists all changes.

## Test environments

* local Windows 11, R 4.5.3, with all suggested packages
* local Windows 11, R 4.6.1, without the suggested packages mvtnorm,
  psych and synthpop, so the tests that need them were skipped
* win-builder, R-devel (2026-12-17 r91109 ucrt)

## R CMD check results

`R CMD check --as-cran` with the PDF manual gave 0 errors, 0 warnings
and 0 notes on both local installs; win-builder reported Status: OK.

## Reverse dependencies

There are no reverse dependencies on CRAN.
