# Compute privacy risk metrics

Computes heuristic diagnostics of how close the synthetic records are to
the real ones: a nearest-neighbor distance ratio, the accuracy of a
real-versus-synthetic classifier and, for numeric sensitive columns, how
well a linear model fitted to the synthetic data predicts them in the
real data. None of these is an estimate of the probability that a person
can be re-identified. For categorical quasi-identifiers and a
categorical target,
[`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
computes the replicated uniques and DiSCO measures.

## Usage

``` r
privacy_risk(x, sensitive_cols = NULL, real = NULL, seed = NULL)
```

## Arguments

- x:

  A `synthetic_data` object from
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md).

- sensitive_cols:

  Character vector (optional). Columns considered sensitive for
  attribute disclosure assessment.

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

A `privacy_assessment` object (tibble) with one row per metric and
columns:

- `metric`, `value`, `risk_level` (for `nn_distance_ratio` a band of the
  distance ratio rather than a risk level, see below);

- `status`: `"ok"`, `"failed"` (a model fit raised an error) or
  `"not_estimable"` (the metric is undefined for these data);

- `reason`: why a metric was not estimated, otherwise `NA`;

- `n`: number of records the value rests on (sampled records per side
  for the distance ratio, rows used in the classifier fit for
  `membership_inference_acc`, real records scored for
  `attribute_disclosure_<column>`, also when the fit failed).

A metric that could not be computed has `value = NA` and
`risk_level = "Not estimated"`. It is never reported as low risk.

## Details

`nn_distance_ratio` divides the median distance from a synthetic record
to the nearest real record by the median distance from a real record to
the nearest other real record, on numeric columns scaled to unit
variance and at most 200 sampled records per side. It is undefined, and
reported as not estimable, when duplicated real records make the
denominator zero, when numeric columns have missing or infinite values
or when the distances overflow.

Its three bands are calibrated, and are the same in
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md):
a synthetic table drawn independently of the real one, from the same
distribution, was simulated 100,000 times over five shapes of
distribution, 1 to 10 columns and 50 to 2,000 records, with 200 sampled
records per side, as in this function. The median ratio was 1.00 and the
pooled 5 percent point 0.79, which rounds to the upper edge, 0.8; about
0.2 percent of the ratios fell below the lower edge, 0.5 (0.16 percent,
with a simulation standard error of 0.01 percent). The bands are
`"typical of independent synthesis"` from 0.8 up,
`"closer than independent synthesis"` from 0.5,
`"very close to the real records"` below. The lower tail of the
simulation depends on the shape of the table, from a 5 percent point of
0.54 for one column and 50 records to 0.94 for ten columns and 2,000, so
a value in the middle band is weak evidence on a narrow or short table.
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
samples the records in the same way, so with the same `seed` the two
functions report the same ratio and the same band. Without a seed they
do so when the two tables hold the same number of records, at most 200,
because every record is then used.

None of the three bands is a risk level, and none says that the data are
private: a ratio says how far synthetic records lie from real ones,
which is not the same question. Duplicated or near-identical real
records, and coarse or discrete columns, shrink the real-to-real
reference distance and inflate the ratio, so a ratio in the top band is
no evidence that records were not copied. Of these cases, only a
reference distance of zero is reported as not estimable.
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
reports `identical_row_share`, the share of synthetic records that match
a real record exactly; a record copied with noise added, as the
bootstrap method makes it, does not match.

`membership_inference_acc` is the in-sample balanced accuracy of a
logistic classifier that separates real from synthetic rows: the mean of
its accuracy on the real records and its accuracy on the synthetic
records, where a record counts as real when its fitted probability
exceeds the share of real records in the fit (0.5 when the two tables
are the same size). It is labeled "Low" when `abs(value - 0.5) < 0.05`,
"Medium" when `abs(value - 0.5) < 0.1` and "High" otherwise. The
classifier is scored on the records it was fitted to, so the value is
biased upward, more so when either table has few rows without missing
numeric values (only these enter the fit) or there are many numeric
columns: two tables of 100 rows with two numeric columns, drawn
independently from the same normal distribution, are labeled "Medium"
about a third of the time. The metric is not a membership inference
attack: no records outside the training data are involved, so it cannot
show whether an individual's presence in the real data can be inferred.

The classifier has the numeric columns as main effects only, so it
detects differences in means much better than differences in spread or
dependence. When the means are equal, the fitted slopes are due to
chance, and the records are in effect split at their common mean in a
random direction: the value then differs from 0.5 by half the difference
between the shares of real and of synthetic records on one side of the
split. Large tables of continuous data whose joint distributions are
symmetric about their means, such as normal data, have equal shares and
score close to 0.5 whatever their spread, correlations or ratio of
sizes. Otherwise the value can be well away from 0.5, on either side,
however large the tables are. With large tables and a single numeric
column, a standard lognormal column against a normal column with the
same mean and standard deviation scores about 0.40 or 0.60, each about
half the time, and a five-point score drawn with probabilities 0.1, 0.2,
0.4, 0.2 and 0.1 scores about 0.40 or 0.60 against synthetic data made
from it by the "bootstrap" or "noise" method, whose noise spreads out
its middle value. In small tables, differences in spread or correlations
add to the upward bias when the tables are the same size and can raise
or lower it when they are not. When the means differ and the tables also
differ in spread or dependence, the ratio of the table sizes can shift
the value by several hundredths, enough to change its risk label.

`attribute_disclosure_<column>` is the squared correlation between a
sensitive numeric column in the real data and its prediction from a
linear model fitted to the synthetic data. Columns that are absent, not
numeric or have no other numeric column to predict from are listed as
not estimable (for a categorical column see
[`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)),
and so are columns with fewer than two real records that have both an
observed value and a prediction, or whose predictions or observed values
are constant.

Without numeric columns, `nn_distance_ratio` and
`membership_inference_acc` are listed as not estimable, with `n = 0`.

The risk levels of `membership_inference_acc` and
`attribute_disclosure_<column>` are fixed thresholds on those values and
are reading aids only. A "Low" label is not a privacy guarantee.
[`print()`](https://rdrr.io/r/base/print.html) marks "Low" and the top
band of the distance ratio with `[-]`, a neutral mark, because neither
is a finding of low risk; "Medium" and "High" are marked `[!]` and
`[X]`.

## References

Snoke J, Raab GM, Nowok B, Dibben C, Slavkovic A (2018). General and
specific utility measures for synthetic data. *Journal of the Royal
Statistical Society A*, 181(3):663–688.
[doi:10.1111/rssa.12358](https://doi.org/10.1111/rssa.12358)

## Examples

``` r
set.seed(42)
real <- data.frame(age = rnorm(100, 65, 10),
                   sbp = rnorm(100, 130, 20))
syn <- synthesize(real, seed = 42)
privacy_risk(syn, seed = 1)
#> 
#> ── Privacy risk assessment 
#> [-] nn_distance_ratio: 0.8985 (typical of independent synthesis)
#> [-] membership_inference_acc: 0.515 (Low)
```
