# Generating and validating synthetic clinical data

## Motivation

Access to individual-level clinical data is often restricted by privacy
regulations and institutional review boards, which makes it hard to
develop and test analysis code, to teach with realistic data, or to
check a method on data shaped like a real table. A synthetic table that
reproduces the statistical properties of the real one can serve these
purposes. This package generates such tables and reports two kinds of
diagnostics: how well the synthetic data reproduce the real data, and
how close the synthetic records lie to the real ones. The privacy and
disclosure measures are heuristic diagnostics, not privacy guarantees.
Whether a synthetic version of confidential data may be shared is a
disclosure-control decision, which these diagnostics cannot settle.

## Example: synthesizing patient records

``` r

library(syntheticdata)
```

The example table has 500 simulated patients. Systolic blood pressure
rises with age, a performance score from 0 to 3 is higher in older
patients, and the outcome is more likely at higher age and less likely
under treatment.

``` r

set.seed(42)
n <- 500
age <- rnorm(n, mean = 65, sd = 12)
sbp <- 135 + 0.8 * (age - 65) + rnorm(n, sd = 18)
treatment <- sample(c("control", "treated"), n, replace = TRUE)
score <- findInterval(0.06 * (age - 65) + rnorm(n), c(-0.5, 0.7, 1.8))
outcome <- rbinom(n, 1, plogis(-0.8 + 0.05 * (age - 65) -
                                 1.2 * (treatment == "treated")))
real <- data.frame(age, sbp, treatment, score, outcome)
head(real)
#>        age      sbp treatment score outcome
#> 1 81.45150 166.6857   control     0       1
#> 2 58.22362 146.0448   treated     0       0
#> 3 69.35754 138.4418   control     3       0
#> 4 72.59435 143.5237   control     1       1
#> 5 69.85122 125.9182   treated     0       0
#> 6 63.72651 130.4150   treated     1       0
```

## Parametric synthesis (Gaussian copula)

The default method joins continuous, binary and ordinal columns by a
Gaussian copula. Every column keeps its observed distribution. The
dependence between two columns is carried by the correlation of two
latent normal variables, which is estimated from the data: by the
correlation of normal scores for two continuous columns, by the
polyserial correlation for an ordinal and a continuous column, and by
the polychoric correlation for two ordinal columns.

``` r

syn <- synthesize(real, method = "parametric", n = 500, seed = 1)
syn
#> 
#> ── Synthetic data (parametric)
#> 500 real -> 500 synthetic records
#> Variables: age, sbp, treatment, score, outcome
#> Column roles: 2 continuous, 3 ordinal
#> ! Real data retained in `$real`: do not share this object as it is.
```

Each column has a role, decided from its observed values. A column with
two values, or a numeric column with few distinct values, is taken as
ordinal:

``` r

syn$roles
#>          age          sbp    treatment        score      outcome 
#> "continuous" "continuous"    "ordinal"    "ordinal"    "ordinal"
head(syn$synthetic)
#> # A tibble: 6 × 5
#>     age   sbp treatment score outcome
#>   <dbl> <dbl> <chr>     <int>   <int>
#> 1  61.1  150. treated       0       0
#> 2  60.0  112. control       1       0
#> 3  59.4  144. control       1       1
#> 4  53.0  111. treated       0       0
#> 5  61.7  138. treated       2       0
#> 6  52.6  139. treated       1       1
```

The two tables can now be compared. First the share of patients with the
outcome in each treatment arm, then the correlations of the numeric
columns:

``` r

outcome_by_arm <- function(d) {
  round(prop.table(table(arm = d$treatment, outcome = d$outcome), 1), 2)
}
outcome_by_arm(real)
#>          outcome
#> arm          0    1
#>   control 0.68 0.32
#>   treated 0.82 0.18
outcome_by_arm(syn$synthetic)
#>          outcome
#> arm          0    1
#>   control 0.71 0.29
#>   treated 0.81 0.19

num <- c("age", "sbp", "score", "outcome")
round(cor(real[num]), 2)
#>          age  sbp score outcome
#> age     1.00 0.44  0.55    0.22
#> sbp     0.44 1.00  0.29    0.10
#> score   0.55 0.29  1.00    0.12
#> outcome 0.22 0.10  0.12    1.00
round(cor(syn$synthetic[num]), 2)
#>          age  sbp score outcome
#> age     1.00 0.52  0.56    0.12
#> sbp     0.52 1.00  0.31    0.05
#> score   0.56 0.31  1.00    0.04
#> outcome 0.12 0.05  0.04    1.00
```

In both tables the outcome is less frequent in the treated arm, every
correlation has the same sign, and no correlation differs by more than
0.11 between the two.

The method reproduces pairwise monotone association, not interactions.
An unordered column with three or more categories is drawn on its own
unless it is named in the `strata` argument, and a message says so; see
[`?synthesize`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
for this and for the handling of missing values.

By default the returned object keeps the real table in `syn$real`, so
that the functions below can compare against it. Saving or sending `syn`
as a whole therefore sends the real records as well. For an object that
holds synthetic records only, use `retain_real = FALSE` and hand the
real table to the validation functions yourself:

``` r

shareable <- synthesize(real, method = "parametric", n = 500, seed = 1,
                        retain_real = FALSE)
names(shareable)
#> [1] "synthetic"    "method"       "n_original"   "n_synthetic"  "variables"   
#> [6] "retains_real" "roles"
validate_synthetic(shareable, real = real, metrics = "distributional")
#> 
#> ── Synthetic data validation
#> ks_statistic_mean: 0.0285 (Good fidelity)
#> tvd_mean: 0.01933
```

Dropping the real table does not by itself make the synthetic records
safe to release. The bootstrap and noise methods resample real rows, and
categorical values are always copied from the data.

## Validation

[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
computes five groups of metrics:

``` r

val <- validate_synthetic(syn, seed = 1)
val
#> 
#> ── Synthetic data validation
#> ks_statistic_mean: 0.0285 (Good fidelity)
#> tvd_mean: 0.01933
#> correlation_diff: 0.0146 (Excellent)
#> correlation_max_diff: 0.1408
#> pair_tvd_max: 0.06
#> discriminative_auc: 0.5281 (Indistinguishable)
#> pmse: 0.0006566
#> pmse_ratio: 1.051
#> nn_distance_ratio: 0.9551 (typical of independent synthesis)
#> identical_row_share: 0
#> real_duplicate_share: 0
```

Each row also reports a `status`. A metric that could not be computed,
for example because a model fit failed, has `value = NA` and status
`"failed"` or `"not_estimable"` with the reason alongside. It is never
given a label such as “Indistinguishable”. A row for which no published
threshold is known is printed without a verdict word. The verdict words
are reading aids only: fixed thresholds on the value, not tests, and
none of them says that a table is fit for a purpose or safe to share.

- **KS statistic**: distributional similarity of the numeric columns
  (lower is better).
- **Total variation distance**: distributional similarity of the
  categorical and discrete columns, here `treatment`, `score` and
  `outcome`. The KS statistic leaves out character and factor columns
  such as `treatment`.
- **Correlation difference**: the Frobenius norm of the difference of
  the two correlation matrices, divided by `p^2`.
- **Largest correlation difference**: the worst single pair, so that one
  badly reproduced pair cannot hide in that average. The association of
  a pair is the latent correlation the copula fits, not a Pearson
  correlation of the values.
- **Largest two-way distance**: the worst pair of categorical or
  discrete columns, measured on their two-way table.
- **Discriminative AUC**: in-sample AUC of a main-effects logistic
  regression of real versus synthetic rows. It detects differences in
  means much better than differences in spread or dependence, and its
  labels depend on the numbers of rows and columns. With equal means, a
  difference in skewness can still move it away from 0.5.
- **pMSE and its ratio**: the propensity score mean squared error of
  Snoke et al. (2018). A logistic model for membership in the synthetic
  table, with every column as a main effect, is fitted to the two tables
  stacked; `pmse_ratio` divides the mean squared distance of its fitted
  probabilities from the synthetic share by the expectation of that
  quantity when the synthetic records are drawn from the real table
  itself, as a resample or from a correct model fitted to it. Such a
  synthesizer scores 1 on average; two tables of the same size drawn
  independently from one distribution score about 2. With main effects
  only, the model sees differences in means and in the shares of
  categories but not in the association between columns: two tables with
  the same means and shares give a `pmse` of 0 whatever their
  associations. The correlation and two-way rows look at pairs.
- **NN distance ratio**: how far synthetic records lie from real ones,
  against how far real records lie from each other. Its bands come from
  a simulation of independent synthesis; none of them says the data are
  private.
- **Identical row share**: the share of synthetic records that hold the
  values of a real record, next to the share of real records the real
  table itself repeats.

The summary rows are means and maxima. The `"details"` attribute says
which column or pair each of them rests on:

``` r

d <- attr(val, "details")
d$variables
#> # A tibble: 7 × 4
#>   column    role       measure           value
#>   <chr>     <chr>      <chr>             <dbl>
#> 1 age       continuous KS              0.052  
#> 2 sbp       continuous KS              0.026  
#> 3 score     ordinal    KS              0.028  
#> 4 outcome   ordinal    KS              0.008  
#> 5 treatment ordinal    total variation 0.0100 
#> 6 score     ordinal    total variation 0.04   
#> 7 outcome   ordinal    total variation 0.00800
head(d$pairs, 4)
#> # A tibble: 4 × 6
#>   column_1 column_2  measure         real synthetic difference
#>   <chr>    <chr>     <chr>          <dbl>     <dbl>      <dbl>
#> 1 age      sbp       normal scores 0.442      0.522     0.0800
#> 2 age      treatment polyserial    0.0634     0.129     0.0657
#> 3 age      score     polyserial    0.595      0.613     0.0181
#> 4 age      outcome   polyserial    0.303      0.163    -0.141
```

The worst pair is the one to look at first:

``` r

assoc <- d$pairs[d$pairs$measure != "two-way TVD", ]
assoc[which.max(abs(assoc$difference)), ]
#> # A tibble: 1 × 6
#>   column_1 column_2 measure     real synthetic difference
#>   <chr>    <chr>    <chr>      <dbl>     <dbl>      <dbl>
#> 1 age      outcome  polyserial 0.303     0.163     -0.141
```

Every categorical marginal is within 0.05 of the real one, no two-way
table is more than 0.1 away, and no pair’s association is more than 0.15
out. No synthetic record holds the values of a real record, and no real
record is repeated in this table, so the two copying rows are both zero.

## Comparing methods

[`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
runs all three synthesis methods on the same data and returns a single
comparison table. With a seed the table is the same on every run:

``` r

comp <- compare_methods(real, seed = 1)
#> Warning: The bootstrap method adds continuous noise to 2 numeric columns with few
#> distinct whole numbers: "score" and "outcome".
#> ℹ They are returned as non-integer values, some below the smallest or above the
#>   largest observed value. Pass them as factors or logical columns, which this
#>   method copies, or use the parametric method.
#> Warning: The noise method adds continuous noise to 2 numeric columns with few distinct
#> whole numbers: "score" and "outcome".
#> ℹ They are returned as non-integer values, some below the smallest or above the
#>   largest observed value. Pass them as factors or logical columns, which this
#>   method copies, or use the parametric method.
comp
#> 
#> ── Synthesis method comparison
#> # A tibble: 33 × 7
#>    method     metric                  value interpretation   status reason     n
#>  * <chr>      <chr>                   <dbl> <chr>            <chr>  <chr>  <int>
#>  1 parametric ks_statistic_mean    0.0285   Good fidelity    ok     NA       500
#>  2 parametric tvd_mean             0.0193   -                ok     NA       500
#>  3 parametric correlation_diff     0.0146   Excellent        ok     NA       500
#>  4 parametric correlation_max_diff 0.141    -                ok     NA       500
#>  5 parametric pair_tvd_max         0.06     -                ok     NA       500
#>  6 parametric discriminative_auc   0.528    Indistinguishab… ok     NA      1000
#>  7 parametric pmse                 0.000657 -                ok     NA      1000
#>  8 parametric pmse_ratio           1.05     -                ok     NA      1000
#>  9 parametric nn_distance_ratio    0.867    typical of inde… ok     NA       200
#> 10 parametric identical_row_share  0        -                ok     NA       500
#> # ℹ 23 more rows
```

The bootstrap and noise methods warn that they add continuous noise to
`score` and `outcome`, which hold a few whole numbers each. In their
synthetic tables these columns hold non-integer values, some below the
smallest or above the largest observed value, which shows in their total
variation distances; the parametric method keeps them discrete. Passed
as factors, such columns would be copied by these two methods.

## Privacy risk assessment

[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
provides further privacy diagnostics with three metrics:
nearest-neighbor distance ratio, real-versus-synthetic classifier
accuracy, and (optionally) attribute disclosure risk for sensitive
columns.

``` r

pr <- privacy_risk(syn, sensitive_cols = "age", seed = 1)
pr
#> 
#> ── Privacy risk assessment
#> [-] nn_distance_ratio: 0.9551 (typical of independent synthesis)
#> [-] membership_inference_acc: 0.519 (Low)
#> [!] attribute_disclosure_age: 0.3983 (Medium)
```

`membership_inference_acc` is the in-sample balanced accuracy of a
classifier separating real from synthetic rows. Like the discriminative
AUC, it detects differences in means much better than differences in
spread or dependence, and it does not show whether a given person’s
presence in the real data can be inferred. Its risk levels, and those of
`attribute_disclosure_age`, are fixed thresholds and reading aids only:
[`print()`](https://rdrr.io/r/base/print.html) marks a “Low” level with
the neutral `[-]`, not with an approval mark. A “Low” label is not a
guarantee of privacy, and a “Medium” or “High” label can come from the
in-sample bias in a small table, from a difference in skewness, or from
the noise that the bootstrap and noise methods add to a discrete column.

The distance ratio carries no risk level. Its bands say where the number
sits against a simulation of synthesis that is independent of the real
table, which is a statement about distances, not about privacy; a value
in the top band is no evidence that no record was copied.
[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
and
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
sample up to 200 records per side in the same way, the number with which
the band edges were set, so with the same seed they report the same
ratio, as they do here.

## Downstream model fidelity

[`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
trains a predictive model on synthetic data and evaluates it on real
data. The real-data baseline uses in-sample evaluation as an upper
bound.

``` r

mf <- model_fidelity(syn, outcome = "outcome")
mf
#> # A tibble: 2 × 5
#>   train_data metric value status reason
#>   <chr>      <chr>  <dbl> <chr>  <chr> 
#> 1 real       auc    0.648 ok     NA    
#> 2 synthetic  auc    0.644 ok     NA
```

A synthetic-trained model with AUC close to the real-trained baseline
indicates that the synthetic data preserves the predictive signal. The
real-trained row above is scored on the records it was fitted to, so it
is an upper bound rather than a fair comparison. Hold part of the real
table out of the synthesis and both models are scored on records neither
has seen:

``` r

train <- real[1:400, ]
held <- real[401:500, ]
syn_train <- synthesize(train, method = "parametric", n = 400, seed = 1)
model_fidelity(syn_train, outcome = "outcome", holdout = held)
#> # A tibble: 2 × 5
#>   train_data metric value status reason
#>   <chr>      <chr>  <dbl> <chr>  <chr> 
#> 1 real       auc    0.628 ok     NA    
#> 2 synthetic  auc    0.608 ok     NA
```

A row that could not be scored reports `status` and `reason` instead of
a bare `NA`.

## Privacy-utility trade-off

A larger `noise_level` moves the synthetic records further from the real
ones, as the distance ratio shows, while the mean KS statistic changes
little until the noise is large. The distance ratio is not a measure of
privacy, as above. Each call warns about `score` and `outcome`, as in
the comparison of methods; the warnings are not shown here:

``` r

results <- list()
for (nl in c(0.05, 0.1, 0.2, 0.5)) {
  s <- synthesize(real, method = "noise", noise_level = nl, seed = 1)
  v <- validate_synthetic(s, seed = 1)
  results <- c(results, list(data.frame(
    noise_level = nl,
    ks = v$value[v$metric == "ks_statistic_mean"],
    nn_ratio = v$value[v$metric == "nn_distance_ratio"]
  )))
}
tradeoff <- do.call(rbind, results)
tradeoff
#>   noise_level     ks  nn_ratio
#> 1        0.05 0.1635 0.6586409
#> 2        0.10 0.1610 1.1979212
#> 3        0.20 0.1640 2.1108075
#> 4        0.50 0.1855 4.1189199
```

## Agreement with synthpop

[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
and
[`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
compute some of the measures that ‘synthpop’ computes too, and the tests
of this package compare their values with those of
[`synthpop::utility.gen()`](https://rdrr.io/pkg/synthpop/man/utility.gen.html)
and
[`synthpop::disclosure()`](https://rdrr.io/pkg/synthpop/man/disclosure.html).
This section lists the cases in which the two packages gave different
values. The cases describe ‘synthpop’ 1.9-2, called on two data frames,
with `print.flag = TRUE`, its default. In that version `print.flag`
changes what `utility.gen()` fits: with `print.flag = FALSE` it keeps a
factor column with a single value in the model, and the fit then stops
with an error. In `disclosure()` the argument only controls what is
printed, so the cases listed for it hold with either setting.

### pMSE

In
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
rows with a missing value are left out of the fit, where `utility.gen()`
instead adds an indicator column for them. A column with a single value
in the rows of the fit is left out of the model, as `utility.gen()`
leaves it out. The two rules part company over a column that holds a
single value in the real table: `utility.gen()` leaves such a column out
when the synthetic table holds a single value in it too, whatever that
value is, or holds it as a character column none of whose values reads
as a number, or all of whose values read as the same number, whereas
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
leaves a column out only when the two tables hold one value between
them. On tables without missing values `pmse` and `pmse_ratio` agree
with the pMSE and S_pMSE of
`utility.gen(method = "logit", maxorder = 0)` apart from those cases,
where the column stays in the model here and helps to tell the two
tables apart, and apart from a column whose kind differs between the two
tables (numbers, dates or times; logical values; factor or character
values): `pmse` and `pmse_ratio` are then not estimable here, while
`utility.gen()` may still return a value.

### Disclosure measures

The differences between
[`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
and `disclosure()` are what our runs of `disclosure()` on two data
frames showed, and the first of them is not a rare case:

- Values that only one table holds. When exactly one of the two tables
  lacked values of the target, or of a single key, that the other one
  had, `DiSCO` and `DiSDiO` of ‘synthpop’ (for a key also `iS` and
  `DiS`) differed from the counts made by hand in two cases: for a
  numeric column without missing values whose values sort differently as
  text and as numbers (9 and 10, say), and, with
  `compare.synorig = FALSE`, for a factor whose levels are not in
  alphabetical order. The difference was up to 83 percentage points.
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  gave the counts made by hand. When each table had a value that the
  other one lacked, and when both had the same values, the two functions
  agreed. The output of `syn()` in ‘synthpop’ met the condition: in our
  runs with the methods `"cart"` and `"sample"` on the complete records
  of survey data shipped with that package, every synthetic value of a
  numeric column was a value of the real data, and a column with many
  distinct values lost some of them in every run. So the real table had
  values that the synthetic one lacked and never the reverse. With such
  a column as target, `DiSCO` of ‘synthpop’ differed from that of
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  in more than half of the runs when its values sorted differently as
  text and as numbers, and in none when they sorted alike, as two-digit
  ages do. For a factor target the two functions agreed in all of them.
- With a single key that is a factor or a character column, `UiOiS` of
  ‘synthpop’ at its default settings also counted the real records with
  a unique key value that no synthetic record had. With
  `compare.synorig = FALSE` it counted such a record only when the key
  was a factor in the synthetic table and the value of the record was
  one of its levels without records, as in a subset before
  [`droplevels()`](https://rdrr.io/r/base/droplevels.html).
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  does not count such records. For a single numeric or logical key, and
  for two keys, the two functions agreed.
- A whole number stored in different ways. For the double `100000` in
  the synthetic table ‘synthpop’ used the text `"1e+05"`: it matched the
  text value `"1e+05"` in the real table and not the label `"100000"`,
  and with `compare.synorig = FALSE` not the integer `100000L` either.
  Here it is the other way round.
- ‘synthpop’ writes a missing value as the label `"Missing"` and joins
  the keys into one string with `" | "`, so a value that is itself
  `"Missing"`, or that contains the separator, can be merged with
  another one there; here they stay apart.
- Missing values in only one of the two tables. At its default settings
  `disclosure()` stopped with an error when a factor or character target
  had missing values in one table only, whichever table it was, and when
  a numeric key or target had them in the synthetic table only. It
  returned values when only a factor or character key had them, in
  either table, and when a numeric column had them in the real table
  only. With `compare.synorig = FALSE` it returned values for factor and
  numeric columns in all these cases, and stopped for a character column
  with missing values. Wherever it returned values in these runs, they
  were the ones
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  gives.
