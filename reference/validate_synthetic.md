# Validate synthetic data quality

Computes utility and privacy metrics comparing synthetic data to the
original real dataset.

## Usage

``` r
validate_synthetic(
  x,
  metrics = c("distributional", "correlation", "discriminative", "utility", "privacy"),
  real = NULL,
  seed = NULL
)
```

## Arguments

- x:

  A `synthetic_data` object from
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md).

- metrics:

  Character vector of groups of metrics:

  - `"distributional"`: KS statistic per numeric column and total
    variation distance per categorical or discrete column.

  - `"correlation"`: Frobenius norm of the difference between the real
    and synthetic correlation matrices, divided by `p^2`; the largest
    difference of a single pair's association; the largest two-way total
    variation distance.

  - `"discriminative"`: in-sample AUC of a real-versus-synthetic
    logistic regression.

  - `"utility"`: propensity mean squared error and its ratio to the
    value expected when the synthetic records are drawn from the real
    table itself.

  - `"privacy"`: nearest-neighbor distance ratio, the share of synthetic
    records that hold the values of a real record, and the share of real
    records that the real table repeats.

- real:

  The real data to compare against. Needed only if `x` was created with
  `retain_real = FALSE`; columns are matched by name.

- seed:

  Random seed for the records sampled by the nearest-neighbor metric:
  `NULL` or a single whole number. If non-NULL, the result does not
  depend on where the RNG stream stands at the time of the call, and the
  RNG state is restored afterward. The generator selected with
  [`RNGkind()`](https://rdrr.io/r/base/Random.html) still matters. With
  `NULL` the current RNG stream is used and advanced.

## Value

A `synthetic_validation` object (tibble) with one row per metric and
columns:

- `metric`, `value`, `interpretation`;

- `status`: `"ok"`, `"failed"` (a model fit raised an error) or
  `"not_estimable"` (the metric is undefined for these data);

- `reason`: why a metric was not estimated, otherwise `NA`;

- `n`: number of records the value rests on (real records for the KS
  statistic and the structural metrics, complete real records for the
  correlation difference, rows used in the classifier or propensity fit,
  sampled records per side for the distance ratio, synthetic records for
  `identical_row_share` and real records for `real_duplicate_share`).

A metric that could not be computed has `value = NA` and
`interpretation = "Not estimated"`, never a label such as
`"Indistinguishable"`. A metric for which no published threshold is
known carries the label `"-"` and is printed without one.

The `"details"` attribute holds two tibbles behind the summary rows:

- `variables`: one row per column and measure, with `column`, `role`,
  `measure` (`"KS"` or `"total variation"`) and `value`.

- `pairs`: one row per pair of columns and measure, with `column_1`,
  `column_2`, `measure`, `real`, `synthetic` and `difference`. For a
  distance (`"two-way TVD"`) there is no value on either side: `real`
  and `synthetic` are `NA` and `difference` is the distance.

Both tibbles hold only the rows of the groups that `metrics` asked for,
and are empty when no group needs them.

## Details

Utility metrics assess how well the synthetic data preserves statistical
properties. The privacy metrics are heuristic diagnostics of how close
the synthetic records are to the real ones, not an estimate of the
probability that a person can be re-identified.

The words in `interpretation`, such as "Good fidelity", "Excellent" or
"Indistinguishable", are reading aids only: fixed thresholds on the
value, not tests. None of them says that a table is fit for a purpose or
safe to share.

Each column is given the role the parametric method of
[`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
would give it, decided from the real table: `"continuous"`, `"ordinal"`
(a logical column, an ordered factor, any column with two values, or a
number, date or time with at most 20 distinct values and on average at
least 5 records per value), `"nominal"` (another factor or character
column) or `"constant"`. "Categorical or discrete" below means a column
whose role is `"nominal"`, `"ordinal"` or `"constant"`. A numeric column
with few distinct values is therefore read twice, once as a number and
once as a set of categories.

`ks_statistic_mean` is the mean Kolmogorov-Smirnov statistic over the
numeric columns and `tvd_mean` the mean total variation distance over
the categorical and discrete columns: half the sum, over the values seen
in either table, of the absolute difference of the two shares. A missing
value counts as a value of its own, so a difference in the rate of
missing values shows up in the distance; the KS statistic instead leaves
missing values out.

`correlation_diff` is the Frobenius norm of the difference between the
real and synthetic correlation matrices of the numeric columns, divided
by `p^2`, where `p` is the number of numeric columns. Its labels use
fixed thresholds (0.05 and 0.1), so they become more lenient as columns
are added.

`correlation_max_diff` is the largest absolute difference of a single
pair's association, so that one badly reproduced pair cannot hide in an
average. It does not use the correlations of `correlation_diff`: the
association of a pair is the correlation of the latent normal variables
behind the two columns, which the parametric method fits and which a
Pearson correlation of discrete values understates. It is estimated by
the Pearson correlation of normal scores for two continuous columns, by
the polyserial correlation for an ordinal with a continuous column, and
by the polychoric correlation for two ordinal columns; the `measure`
column of the pair details names the estimator the real table used. The
categories of a factor are taken in the order of its levels in the real
table, in both tables, as
[`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
takes them. Which of the three is used depends on the number of distinct
values a column has in the table at hand, so it can differ between the
two tables when the synthesis has changed that number, as the noise
method does; all three estimate the same latent correlation. An
unordered categorical column carries no ordering, so a pair that holds
one has no correlation and is not covered by this row.

`pair_tvd_max` is the largest total variation distance between the
two-way tables of a pair of categorical or discrete columns. It covers
the pairs of an unordered column with another categorical or discrete
column, which `correlation_max_diff` leaves out, and reads any
difference in a joint distribution, not only a monotone one. A pair of
an unordered column with a continuous one is covered by neither row.

`pmse` is the propensity score mean squared error of Snoke et al.
(2018), computed from a logistic model of membership in which every
column is a main effect and nothing else: the two tables are stacked,
the model is fitted, and `pmse` is the mean over the stacked rows of the
squared distance between the fitted probability and `c`, the share of
synthetic rows. With main effects only, the model can use differences in
the means of numeric columns and in the shares of categories, but not in
spread or in the association between columns: two tables with the same
means and shares give a fit with the intercept alone and a `pmse` of 0,
whatever their associations. `pmse` therefore cannot see a change in the
association between columns; `correlation_max_diff` and `pair_tvd_max`
look at pairs. `pmse_ratio` divides it by `(k - 1) * (1 - c)^2 * c / n`
for a model with `k` estimated coefficients and `n` stacked rows. That
is the expectation of `pmse` when the synthetic records are drawn from
the real table itself, as a resample or from a correct model fitted to
it, so the ratio is then 1 on average: over five simulated designs in
which the synthetic table was a resample of the real records, it
averaged 1.01 to 1.04. Two tables drawn independently from one
distribution do not give 1, because the sampling noise of the real table
then counts as well: their ratio averages about `1 / (1 - c)`, 2 for
tables of equal size (1.99 over 1,000 simulated pairs of normal tables
of 200 rows). A larger ratio means the model can tell the two tables
apart. Neither row carries a verdict word, because no published
threshold separates an acceptable ratio from a poor one. Rows with a
missing value are left out of the fit, and a column with a single value
in the rows of the fit is left out of the model. On tables without
missing values both values agree with
`synthpop::utility.gen(method = "logit", maxorder = 0)` apart from a few
cases, which the vignette lists
([`vignette("introduction", package = "syntheticdata")`](https://cuiweig.github.io/syntheticdata/articles/introduction.md)).

`identical_row_share` is the share of synthetic records that hold the
values of some real record, compared exactly over all columns; a matrix
or data-frame column is compared on each of its own columns, and a
complex column on its real and imaginary parts. It is reported next to
`real_duplicate_share`, the share of real records that the real table
itself repeats, because a table whose records repeat can be reproduced
without copying anything: a synthetic record that matches a real one is
only evidence of copying when the real table does not hand out that
combination of values freely.

`discriminative_auc` is the in-sample AUC of a main-effects logistic
regression of real versus synthetic rows. It is labeled
"Indistinguishable" when `abs(value - 0.5) < 0.05`, "Acceptable" when
`abs(value - 0.5) < 0.1` and "Distinguishable" otherwise. It detects
differences in means much better than differences in spread or
dependence, and its labels depend on the numbers of rows and columns.
When the means are equal, tables that differ in skewness can still score
away from 0.5, on either side, however large they are: a single standard
lognormal column against a normal column with the same mean and standard
deviation scores about 0.46 or 0.54. `membership_inference_acc` in
[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md),
from the same classifier, scores about 0.40 or 0.60 for that column, but
for normal columns that differ only in their means the AUC is further
from 0.5.

`nn_distance_ratio` divides the median distance from a synthetic record
to the nearest real record by the median distance from a real record to
the nearest other real record, on numeric columns scaled to unit
variance and at most 200 sampled records per side. Its three bands are
calibrated, and are the same in
[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md):
a synthetic table drawn independently of the real one, from the same
distribution, was simulated 100,000 times over five shapes of
distribution, 1 to 10 columns and 50 to 2,000 records, with the 200
sampled records per side of this function. The median ratio was 1.00 and
the pooled 5 percent point 0.79, which rounds to the upper edge, 0.8;
about 0.2 percent of the ratios fell below the lower edge, 0.5 (0.16
percent, with a simulation standard error of 0.01 percent). The bands
are `"typical of independent synthesis"` from 0.8 up,
`"closer than independent synthesis"` from 0.5,
`"very close to the real records"` below. The lower tail of the
simulation depends on the shape of the table, from a 5 percent point of
0.54 for one column and 50 records to 0.94 for ten columns and 2,000, so
a value in the middle band is weak evidence on a narrow or short table.
[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
samples the records in the same way, so with the same `seed` the two
functions report the same ratio and the same band. Without a seed they
do so when the two tables hold the same number of records, at most 200,
because every record is then used.

No band says that the data are private. Duplicated or near-identical
real records, and coarse or discrete columns, shrink the real-to-real
reference distance and inflate the ratio, so a ratio in the top band, or
far above it, is no evidence that records were not copied. Of these
cases, only a reference distance of zero is reported as not estimable.
`identical_row_share` counts the synthetic records that match a real
record exactly; a record copied with noise added, as the bootstrap
method makes it, does not match and is not counted.

The distance ratio is undefined, and reported as not estimable, when
duplicated real records make its denominator zero, when numeric columns
have missing or infinite values or when the distances overflow. The
correlation difference is not estimable when a numeric column is
constant or has infinite values or when one of the tables has fewer than
two complete records, and the KS statistic when a numeric column has no
observed values in one of the tables. `correlation_max_diff` is not
estimable when every pair has fewer than ten records in which both
columns are observed or a column that is constant in one of the tables.
`identical_row_share` and `real_duplicate_share` are not estimable, with
`n = 0`, when a column holds values that cannot be compared exactly (a
list column, an S4 object or an array of more than two dimensions), and
`identical_row_share` also when a column has a different shape in the
two tables, such as a matrix column with a different number of columns.
A requested metric that needs numeric columns is listed as not
estimable, with `n = 0`, when the table has none, and so is the
correlation difference when it has fewer than two, `tvd_mean` when the
table has no categorical or discrete column, `correlation_max_diff` and
`pair_tvd_max` when it has fewer than two columns of the kind they need,
and every row that rests on the synthetic table when that table has no
records.

## References

Snoke J, Raab GM, Nowok B, Dibben C, Slavkovic A (2018). General and
specific utility measures for synthetic data. *Journal of the Royal
Statistical Society A*, 181(3):663–688.
[doi:10.1111/rssa.12358](https://doi.org/10.1111/rssa.12358)

## Examples

``` r
set.seed(42)
real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
syn <- synthesize(real, seed = 42)
val <- validate_synthetic(syn, seed = 1)
val
#> 
#> ── Synthetic data validation 
#> ks_statistic_mean: 0.05 (Good fidelity)
#> tvd_mean: not estimated (no categorical or discrete columns)
#> correlation_diff: 0.0141 (Excellent)
#> correlation_max_diff: 0.09826
#> pair_tvd_max: not estimated (fewer than two categorical or discrete columns)
#> discriminative_auc: 0.5041 (Indistinguishable)
#> pmse: 4.232e-05
#> pmse_ratio: 0.03386
#> nn_distance_ratio: 0.8985 (typical of independent synthesis)
#> identical_row_share: 0
#> real_duplicate_share: 0

# which column or pair is behind a summary row
attr(val, "details")$variables
#> # A tibble: 2 × 4
#>   column role       measure value
#>   <chr>  <chr>      <chr>   <dbl>
#> 1 age    continuous KS       0.04
#> 2 sbp    continuous KS       0.06
attr(val, "details")$pairs
#> # A tibble: 1 × 6
#>   column_1 column_2 measure         real synthetic difference
#>   <chr>    <chr>    <chr>          <dbl>     <dbl>      <dbl>
#> 1 age      sbp      normal scores 0.0661   -0.0322    -0.0983
```
