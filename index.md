# syntheticdata

*Synthetic Clinical Data with Utility and Disclosure Diagnostics*

`syntheticdata` makes synthetic versions of a single clinical table by
one of three simple methods and reports how well they reproduce the real
data and how close their records lie to the real ones, for analysts who
want such a table to develop and test analysis code, to teach, or to
check methods.

Close agreement with the real table does not rule out synthetic records
identical to real ones. On Fisher’s iris data (Figure 1), the Gaussian
copula reproduces the marginal distributions and the correlations well,
and one of its 150 records matches a real record exactly.
`syntheticdata` reports such matches in the same output as the utility
measures, next to how often the real table repeats its own records.

![Densities, correlations and nearest-neighbor distances of real and
synthetic iris data](reference/figures/fig1_synthetic_validation.png)

> **Figure 1 \| Utility and disclosure diagnostics for a synthetic
> version of Fisher’s iris data.** The figure and the numbers in this
> caption were produced with version 0.1.2 of the package by
> `inst/scripts/gen_figures.R`, which is kept in the GitHub repository
> and not in the package. The four measurements of the 150 flowers were
> synthesized via Gaussian copula and the species drawn from its
> observed frequencies. (**a**) Densities of the real (shaded) and
> synthetic (line) values, with the two-sample KS statistic of each
> measurement (mean 0.06). (**b**) Correlation of each pair of
> measurements, real against synthetic; the dashed line marks equality
> (Frobenius diff = 0.0169). SL, sepal length; SW, sepal width; PL,
> petal length; PW, petal width. (**c**) Distance from each synthetic
> record to its nearest real record and from each real record to its
> nearest other real record, with the measurements scaled by their
> standard deviations in the real data; dashed lines mark the medians.
> The synthetic median is 1.475 times the real one, the nearest-neighbor
> distance ratio. Two synthetic records lie at distance 0; one of them
> (0.7%) also has the species of its real match and so is identical to a
> real record. The real data hold one pair of identical records. Data:
> the iris measurements collected by Anderson (1935) and published by
> Fisher (1936), as supplied with R in
> [`datasets::iris`](https://rdrr.io/r/datasets/iris.html).

## Overview

Not intended for:

- deciding whether a synthetic version of confidential data may be
  shared: that is a disclosure-control decision, which these heuristic
  diagnostics cannot settle. They are not privacy guarantees, and no
  method here offers a formal guarantee such as differential privacy;
- longitudinal, linked or time-to-event data: each method treats the
  rows of one table as independent records;
- data whose analysis rests on relations that the parametric method does
  not reproduce, such as interactions, non-monotone relations and
  structural zeros (see
  [`?synthesize`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)).

What it does:

- **Generation**: a Gaussian copula for continuous, binary and ordinal
  columns (latent correlations from normal scores, polyserial and
  polychoric estimates; unordered categorical columns are drawn on their
  own unless named in `strata`), bootstrap with noise, Laplace noise
  perturbation
- **Validation**: distributional fidelity of numeric columns (KS) and of
  categorical ones (total variation distance), correlation preservation
  as an average and as the worst single pair, two-way tables of
  categorical pairs, discriminative accuracy, and the pMSE and its ratio
  (Snoke et al. 2018), whose propensity model has main effects only and
  so cannot see a change in the association between columns
- **Privacy diagnostics**: nearest-neighbor distance ratio with
  simulation-calibrated bands, share of synthetic records that match a
  real record next to the share of real records that the real table
  repeats, real-versus-synthetic classifier accuracy, attribute
  disclosure risk, and with
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  replicated uniques and DiSCO for chosen keys
- **Benchmarking**:
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  runs all methods on the same data;
  [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  compares a model trained on synthetic data with one trained on real
  data, both evaluated on the real table or on real records held out of
  the synthesis

`synthpop` synthesizes confidential microdata in general and has utility
and disclosure measures of its own; `simPop` simulates populations from
survey data. `syntheticdata` is aimed at clinical tables and puts
privacy diagnostics next to the utility measures. Besides base R it
depends on `cli`, `dplyr` and `tibble` only.

------------------------------------------------------------------------

## Why syntheticdata?

| Package | Focus | syntheticdata difference |
|----|----|----|
| [`synthpop`](https://CRAN.R-project.org/package=synthpop) | Synthetic versions of confidential microdata in general: sequential conditional synthesis of numeric and categorical variables together (CART, ctree, ranger, parametric and log-linear methods), with missing-value codes, survival times, strata and rules; utility measures of its own (`utility.gen()` for the pMSE and related statistics, `utility.tab()` for tables of counts, `compare()` for marginals and fitted models) and disclosure measures (`disclosure()`, `multi.disclosure()`) | syntheticdata uses a Gaussian copula over mixed column types and reports a nearest-neighbor distance ratio, a real-versus-synthetic classifier and the share of synthetic records that match a real one; on tables without missing values its `pmse` row reproduces `utility.gen(method = "logit", maxorder = 0)`, apart from the cases listed in the vignette |
| [`flexsynth`](https://CRAN.R-project.org/package=flexsynth) | Sequential CART, random forest and GLM synthesis of flat, longitudinal and linked tables, with missing-value indicators, an opt-in (epsilon, delta) differential privacy track, holdout membership inference, TCAP, pMSE and pooled inference | syntheticdata synthesizes one flat table, has no differential privacy option and no pooled inference |
| [`rsdv`](https://CRAN.R-project.org/package=rsdv) | Gaussian copula synthesis with parametric marginal selection, categorical and boolean columns in the joint copula, metadata, constraints, conditional sampling, and quality, machine-learning efficacy and privacy reports | the copula of syntheticdata takes continuous, binary and ordinal columns and draws unordered categories on their own unless they are named in `strata`; besides the copula it has two resampling methods and key-based disclosure measures |
| [`SynthesizerPlus`](https://CRAN.R-project.org/package=SynthesizerPlus) | Copula-based synthesis of mixed types with evaluation tools and a vignette on releasing confidential microdata | besides a Gaussian copula, syntheticdata has two resampling methods and compares the three in one call |
| [`synthesizer`](https://CRAN.R-project.org/package=synthesizer) | Light synthesis (imports `stats` only, two exported functions) of numeric, categorical, mixed and time-series data, with one parameter that trades rank correlation with the original data against decorrelation; reproduces missing-data patterns | `synthesizer` has no utility or privacy metrics; syntheticdata reports both |
| [`arf`](https://CRAN.R-project.org/package=arf) | Adversarial random forests for density estimation and generation with mixed continuous and categorical data (Watson et al., AISTATS 2023), capturing non-linear and categorical dependence | `arf` has no utility or privacy evaluation; syntheticdata reports both, but its Gaussian copula does not capture non-linear dependence |
| [`riskutility`](https://CRAN.R-project.org/package=riskutility) | Evaluation only: distance-based measures (`dcr`, `nndr`, `ims`) with a train/holdout comparison, the CAP family, membership inference, singling out and linkability, k-anonymity and l-diversity, and utility measures (pMSE, SPECKS, energy distance, MMD, TSTR); accepts data frames and wraps `synthpop`, `simPop` and `sdcMicro` output; states that its metrics are empirical, not guarantees | `riskutility` generates no synthetic data; syntheticdata generates the data and has a smaller set of diagnostics |
| [`dataganger`](https://CRAN.R-project.org/package=dataganger) | Synthetic doubles for prototyping, teaching and app development, with data profiling, utility comparison and disclosure-risk warnings; states that its outputs do not guarantee privacy | `dataganger` also assesses and enforces k-anonymity, which syntheticdata does not; syntheticdata reports distance-ratio, classifier and disclosure diagnostics instead |
| [`tidysynthesis`](https://CRAN.R-project.org/package=tidysynthesis) | A `tidymodels` interface for sequential synthesis with any `parsnip` model, noise mechanisms and constraints (arXiv 2607.12611); its documented functions include a KS distance but no disclosure-risk measures | syntheticdata has three fixed methods and its own diagnostics, and besides base R imports only `cli`, `dplyr` and `tibble` |
| [`sdcMicro`](https://CRAN.R-project.org/package=sdcMicro) | Disclosure-risk estimation and anonymization of the original microdata | syntheticdata replaces the records with synthetic ones instead of anonymizing them |
| [`simPop`](https://CRAN.R-project.org/package=simPop) | Synthetic populations with hierarchical structure from survey data | syntheticdata integrates privacy diagnostics (NN ratio, real-versus-synthetic classifier, matching records) |
| [`simstudy`](https://CRAN.R-project.org/package=simstudy) | Simulation of study data from user-specified distributions | syntheticdata generates from real data, not from specified distributions |

The rows on other packages summarize their CRAN pages and documentation
as of December 2026.

In syntheticdata, generation, privacy diagnostics and downstream model
fidelity work on one object, and a diagnostic that cannot be computed
says why instead of returning a number.

``` r

# One object through the workflow
syn <- synthesize(clinical_data, method = "parametric")
privacy_risk(syn, sensitive_cols = "age")
disclosure_risk(syn, keys = c("sex", "age_group"), target = "diagnosis")
model_fidelity(syn, outcome = "readmission")
```

[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
assesses numeric sensitive columns only; a categorical one, such as a
diagnosis, is listed there as not estimable.
[`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
takes categorical keys and a categorical target and computes the
replicated-uniques and DiSCO measures of Raab, Nowok and Dibben as
[`synthpop::disclosure()`](https://rdrr.io/pkg/synthpop/man/disclosure.html)
defines them, without that function’s grouping, exclusion and checking
options; the values depend on the keys chosen and a low value is not a
guarantee.

------------------------------------------------------------------------

## Installation

``` r

# Stable release from CRAN
install.packages("syntheticdata")

# Development version from GitHub
# devtools::install_github("CuiweiG/syntheticdata")
```

## Quick start

``` r

library(syntheticdata)

# Synthesize from real clinical data. Species is an unordered category:
# named in `strata`, it keeps its association with the measurements,
# which are synthesized within each species
syn <- synthesize(iris, method = "parametric", seed = 42,
                  strata = "Species")
syn

# Validate utility and privacy
validate_synthetic(syn, seed = 1)

# `syn` keeps the real table in `syn$real`. To pass on synthetic
# records only, leave it out and supply it where it is needed.
shareable <- synthesize(iris, method = "parametric", seed = 42,
                        strata = "Species", retain_real = FALSE)
validate_synthetic(shareable, real = iris, seed = 1)
```

In
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md),
[`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
and
[`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md),
a value that cannot be computed is returned as `NA` with a `status` and
a `reason`, never with a low-risk label. The risk labels come from fixed
thresholds, for a first reading, and are not a privacy guarantee. A
metric for which no published threshold is known carries no verdict word
at all. `attr(validate_synthetic(syn), "details")` holds the per-column
and per-pair tables behind the summary rows.

## Functions

| Function | Description |
|----|----|
| [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md) | Generate synthetic data (parametric / bootstrap / noise) |
| [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md) | Compute utility and privacy metrics (KS, total variation, correlation, pMSE ratio, AUC, NN ratio, copied records) |
| [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md) | Benchmark all 3 methods on the same dataset |
| [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md) | Privacy diagnostics (NN ratio, real-vs-synthetic classifier accuracy, attribute disclosure) |
| [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md) | Identity and attribute disclosure measures for chosen categorical keys and a target (replicated uniques, DiSCO) |
| [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md) | Synthetic-trained versus real-trained model, evaluated on the real table or on held-out records |

------------------------------------------------------------------------

## Key references

- Anderson E (1935). The irises of the Gaspe Peninsula. *Bulletin of the
  American Iris Society* 59:2-5.
- Fisher RA (1936). The use of multiple measurements in taxonomic
  problems. *Annals of Eugenics* 7(2):179-188.
  <https://doi.org/10.1111/j.1469-1809.1936.tb02137.x>
- Jordon J, Szpruch L, Houssiau F, Bottarelli M, Cherubin G, Maple C,
  Cohen SN, Weller A (2022). Synthetic Data – what, why and how? *arXiv
  preprint* arXiv:2205.03257.
  <https://doi.org/10.48550/arXiv.2205.03257>
- Nelsen RB (2006). *An Introduction to Copulas*. Springer, New York.
  <https://doi.org/10.1007/0-387-28678-0>
- Olsson U (1979). Maximum likelihood estimation of the polychoric
  correlation coefficient. *Psychometrika* 44(4):443-460.
  <https://doi.org/10.1007/BF02296207>
- Olsson U, Drasgow F, Dorans NJ (1982). The polyserial correlation
  coefficient. *Psychometrika* 47(3):337-347.
  <https://doi.org/10.1007/BF02294164>
- Raab GM, Nowok B, Dibben C (2024). Practical privacy metrics for
  synthetic data. *arXiv preprint* arXiv:2406.16826.
  <https://doi.org/10.48550/arXiv.2406.16826>
- Snoke J, Raab GM, Nowok B, Dibben C, Slavkovic A (2018). General and
  specific utility measures for synthetic data. *JRSS-A* 181(3):663-688.
  <https://doi.org/10.1111/rssa.12358>

## License

MIT
