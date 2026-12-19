# Changelog

## syntheticdata 0.1.2

CRAN release: 2026-12-19

- Released on CRAN on 19 December 2026.

### Real data in the returned object

- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  has always kept a full copy of the input in `$real`. The help page,
  the first example and [`print()`](https://rdrr.io/r/base/print.html)
  now say so: saving or sending the whole object sends the real records
  too.
- New argument `retain_real`. With `retain_real = FALSE` the object
  holds synthetic records only; the element `$retains_real` records the
  choice. The default stays `TRUE` in this release and will become
  `FALSE` in a later one.
- The synthetic table no longer carries attributes set on the input data
  frame, names set on the elements of a column, or attributes of atomic
  columns such as variable and value labels: such a column keeps only
  the attributes its type needs, such as its class, factor levels and
  time zone. List, `POSIXlt`, data-frame and S4 columns are copied with
  their attributes by the bootstrap and noise methods. Factor levels are
  kept, including levels that no synthetic row uses; the help page says
  so.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  take the real table through a new `real` argument, for objects created
  without it.

### Parametric method

- The parametric method of
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  is now a Gaussian copula for mixed columns. Besides continuous columns
  it models binary and ordinal ones: logical columns, ordered factors,
  factors and character columns with two values, and numbers, dates and
  times with two distinct values, or with at most 20 distinct values and
  on average at least 5 observations per value. The latent correlation
  of each pair is estimated by the correlation of normal scores (two
  continuous columns), the polyserial correlation (ordinal with
  continuous) or the polychoric correlation (two ordinal columns;
  tetrachoric for two binary ones). Until now the copula was fitted to
  the numeric columns only and took each of them as continuous. That
  weakened every association of a discrete column: for a 0/1 column with
  prevalence `p` and a continuous column, the synthetic correlation was
  about `dnorm(qnorm(p))^2 / (p * (1 - p))` times the real one, 0.64 for
  `p = 0.5` and 0.34 for `p = 0.1`. In a simulated table of 20,000 rows
  with a latent correlation of 0.7, the slope of a logistic regression
  of the 0/1 column on the continuous one fell from 1.67 to 0.80 for
  `p = 0.5` and from 1.83 to 0.49 for `p = 0.1`. A two-level character
  or factor column was drawn on its own, so a treatment-by-outcome table
  came back with the same outcome rate in both arms. These associations
  are now reproduced. For a seeded call the synthetic table differs from
  that of 0.1.1.
- The parametric method returns columns in their type and class. Integer
  columns stay integer, 0/1 columns hold 0 and 1 only, and a numeric
  column whose observed values are all whole numbers gets whole numbers;
  these used to come back as double with values in between. Logical
  columns, factors (with all levels and their order), `Date`, `POSIXct`
  and `difftime` columns come back as such; they used to come back as
  character. Code that converted them back is no longer needed, and code
  that expects character columns has to be changed. Ordinal columns,
  among them numeric columns with few distinct values, return observed
  values only.
- Unordered factors and character columns with three or more values are
  drawn from their observed frequencies, independently of the other
  columns, as before.
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  now says so in a message that names them.
- New argument `strata` for the parametric method: the table is split by
  the combinations of the named columns, the number of synthetic rows
  per stratum is drawn from a multinomial distribution with the observed
  shares, and each stratum is synthesized from its own rows. This keeps
  the associations of an unordered categorical column. A stratum with
  one row is an error, strata with fewer than 30 rows give a warning,
  and the bootstrap and noise methods refuse the argument.
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  gains the argument too and passes it to the parametric method; the
  bootstrap and noise methods, which resample whole rows, are run
  without it.
- The parametric method accepts missing values in every column. Each
  synthetic row takes the pattern of missing values of a real row drawn
  with replacement, which keeps the rate of missing values of each
  column and which columns are missing together, but no relation between
  missingness and the values; correlations are estimated from pairwise
  complete rows. A missing value in a numeric column was an error. In a
  character, factor or logical column missing values were dropped
  without a message, so the synthetic column had none.
- The fit of the parametric method no longer uses random numbers: tied
  values get average ranks, where they were ranked in random order. This
  alone changes the result of a seeded call, also for a table of
  continuous columns without ties.
- With a seed, the parametric method draws its random numbers from a
  stream of its own, seeded with one integer drawn after
  `set.seed(seed)`. Since the fit uses no random numbers, it would
  otherwise draw the random numbers of a table simulated after
  [`set.seed()`](https://rdrr.io/r/base/Random.html) with the same seed,
  and could give back that table’s rows.
- A pair of columns with fewer than 10 rows in which both are observed,
  or with a column that is constant in those rows, gets the latent
  correlation 0 and is named in a warning. Tables with fewer than 10
  rows are therefore synthesized column by column, with that warning;
  correlations used to be estimated from two rows upward. If the matrix
  of pairwise estimates is not positive definite, it is replaced by a
  nearby correlation matrix, with a message when an entry changes by
  more than 0.02.
- With the parametric method the returned object has a new element
  `$roles`, the role of each column (`"continuous"`, `"ordinal"`,
  `"nominal"`, `"constant"` or `"stratum"`), and
  [`print()`](https://rdrr.io/r/base/print.html) shows how many columns
  have each role. No estimate from the real data is stored.
- With the parametric method, a column that is not logical, numeric,
  character, a factor, a `Date`, `POSIXct` or `difftime` stops
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  with an error that names it. List, data-frame, matrix, `POSIXlt` and
  raw columns used to stop it with an error from a base R function.
  Complex columns used to be returned as character and S4 numeric
  vectors as plain numbers; both are now an error.

### Synthesis

- The bootstrap and noise methods returned a numeric column as all `NA`
  when it had a single missing value, because the scale of the noise was
  computed without removing missing values. In a column with at least
  two observed values, a synthetic value is now missing only where the
  real value it was drawn from is missing.
- The bootstrap and noise methods warn when they add continuous noise to
  numeric columns whose observed values are few distinct whole numbers
  (two, or at most 20 with on average at least 5 observations per
  value), such as 0/1 indicators, counts and scores, and name these
  columns. As before, the columns are returned as double, as non-integer
  values, some below the smallest or above the largest observed value.
- With the parametric method, a column with nothing but missing values
  stopped
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  and
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  with an error from
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) or
  [`sample()`](https://rdrr.io/r/base/sample.html).
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  now stops before synthesis with an error that names the columns.
- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  checks that `n` is a single whole number of zero or more and that
  `noise_level` is a single finite number of zero or more. Other values
  used to give errors from base R functions or were accepted without a
  message; a missing or negative `noise_level` could make whole numeric
  columns missing. The parametric method now works for `n = 0`.
- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  stops with an error when `data` has no rows and `n` is above zero. The
  bootstrap and noise methods returned an empty table while the object
  reported `n` synthetic records. The parametric method says that it
  needs at least two rows when there are numeric columns; it stopped
  with an error from [`cor()`](https://rdrr.io/r/stats/cor.html).

### Metrics that could not be estimated

- A failed classifier fit used to be scored 0.5 and reported as “Low”
  risk by
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and “Indistinguishable” by
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md);
  a failed attribute-disclosure model was scored 0 and reported as
  “Low”. These rows now have `value = NA` and the label “Not estimated”.
  Results from 0.1.0 and 0.1.1 that show exactly 0.5 or 0 for these
  metrics should be recomputed.
- The nearest-neighbor distance ratio is `NA` and not estimable when
  duplicated real records make its denominator zero, when numeric
  columns have missing or infinite values, or when the distances
  overflow. With duplicates it used to be `Inf`, reported as “Low” risk
  and “Good privacy”. Only a denominator of exactly zero is caught:
  fewer duplicates, near-identical records and coarse or discrete
  columns still shrink it and inflate the ratio, so a high ratio is no
  evidence that records were not copied.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  stopped with an error from
  [`ks.test()`](https://rdrr.io/r/stats/ks.test.html) or
  [`cor()`](https://rdrr.io/r/stats/cor.html) when a numeric column had
  no observed values. These metrics are now reported as not estimable.
- The result tables of
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  gain the columns `status` (`"ok"`, `"failed"`, `"not_estimable"`),
  `reason` and `n`. Failed metrics stay in the
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  table.
- Sensitive columns that
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  cannot assess (absent, not numeric, no other numeric column) are
  listed as not estimable rather than dropped.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  list metrics that the columns of the table rule out as not estimable
  rather than dropping them: `correlation_diff` with fewer than two
  numeric columns, and every metric that needs a numeric column when
  there is none.
  [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md)
  stopped with an error for a table without numeric columns; it now
  returns the full table.
- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  stopped with a parse error when a column used in a model had a name
  that is not syntactic in R, such as `"systolic bp"`. Such names now
  work.
- The classifier metrics are computed on the rows the fit used, whatever
  the `na.action` option, so missing values no longer misalign
  predictions and labels.
- `membership_inference_acc` in
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  is now the balanced accuracy: the mean of the accuracy on the real and
  on the synthetic records, with a record counted as real when its
  fitted probability exceeds the share of real records in the fit. Plain
  accuracy with a cut-off of 0.5 scored the share of the larger table
  when the two tables differed in size, as with `synthesize(n = )` other
  than the number of real rows or with missing values in the real table,
  and so gave “Medium” or “High” risk to tables the classifier could not
  tell apart. With tables of equal size the value is unchanged. The
  value is computed on the records the classifier was fitted to, so it
  is biased upward, more so when either table has few rows without
  missing numeric values or there are many numeric columns: two tables
  of 100 rows drawn from the same distribution can be labeled “Medium”.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  returns `NA` rather than an AUC of 0.5 when the real outcome has a
  single class.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  reports a row as not estimable, with the reason “the outcome has a
  single value in the training data”, when the outcome holds a single
  value in the table the model is fitted to. Such a model has learned
  nothing, but its predictions can differ by rounding error, so the row
  used to carry a number with status `"ok"`: for example an AUC for a
  synthetic table of a rare outcome that holds no event, or an `r2` for
  a constant numeric outcome such as 5.123456789.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  leaves rows with a missing predictor or outcome value out of the fits
  and the evaluation, whatever the `na.action` option. Their missing
  predictions used to rank above every other score in the AUC and made
  `r2` `NA`. A 0/1 outcome with missing values is now scored by AUC; it
  was treated as continuous.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  reads a factor or character outcome with two values as binary and
  scores it by AUC, with the later factor level, or the later of the two
  values in sorted order, coded 1. A factor outcome stopped the call
  with an error from [`cor()`](https://rdrr.io/r/stats/cor.html), and a
  character outcome gave `NA`. A factor or character outcome with more
  than two values is now an error that says so, as is one with two
  values when a logical or numeric column in another table adds values
  of its own: 0 and 1 beside `"no"` and `"yes"` make four classes. A
  logical outcome counts as 0 for `FALSE` and 1 for `TRUE` and is scored
  by AUC, as before, so one table may hold the outcome as a logical
  column and another as a 0/1 column. An outcome that is logical in one
  table and numeric with values other than 0 and 1 in another is an
  error that names the tables, since it is neither binary nor continuous
  in all of them.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  gave an AUC of `NA` when the numbers of records in the two classes
  compared, real and synthetic rows or the two outcome values,
  multiplied to more than `.Machine$integer.max`, for example 50,000 of
  each. The counts are now multiplied as doubles.

### Validation and privacy diagnostics

- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  reports the propensity score mean squared error of Snoke et
  al. (2018). The new group of metrics `"utility"`, reported by default,
  holds `pmse` and `pmse_ratio`: the two tables are stacked, a logistic
  model of membership with every column as a main effect is fitted, and
  `pmse` is the mean squared distance of its fitted probabilities from
  the share of synthetic rows. With main effects only, the model sees
  differences in the means of numeric columns and in the shares of
  categories, but not in spread or in the association between columns:
  tables with the same means and shares give a `pmse` of 0. `pmse_ratio`
  divides that by `(k - 1) * (1 - c)^2 * c / n`, its expectation when
  the synthetic records are drawn from the real table itself, as a
  resample or from a correct model fitted to it, so the ratio is then 1
  on average. Two tables drawn independently from one distribution give
  about `1 / (1 - c)` instead, 2 for tables of equal size. A column with
  a single value in the rows of the fit is left out of the model, as
  [`synthpop::utility.gen()`](https://rdrr.io/pkg/synthpop/man/utility.gen.html)
  leaves it out. On tables without missing values both values agree with
  `synthpop::utility.gen(method = "logit", maxorder = 0)`, except for a
  column that holds a single value in the real table and some other
  value in the synthetic table, where the synthetic table holds a single
  value in it or holds it as a character column none of whose values
  reads as a number, or all of whose values read as the same number:
  `utility.gen()` leaves such a column out, while here it stays in the
  model and helps to tell the two tables apart. A column whose kind
  differs between the two tables (numbers, dates or times; logical
  values; factor or character values) leaves both values not estimable
  here, while `utility.gen()` may still return them.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  compares the distributions of categorical and discrete columns and
  reports the worst single pair of columns. `tvd_mean` is the mean total
  variation distance of the marginal of each categorical or discrete
  column; character, factor and logical columns had no distributional
  metric before. `pair_tvd_max` is the largest such distance between the
  two-way tables of a pair of them; `correlation_max_diff` is the
  largest absolute difference of a single pair’s latent correlation,
  next to the Frobenius average that `correlation_diff` already gave.
  The categories of a factor are taken in the order of its levels in the
  real table, as the parametric method takes them. On the vignette table
  the bootstrap and noise methods score `tvd_mean` 0.67 and
  `pair_tvd_max` 1.00, against 0.02 and 0.06 for the copula, because
  they add continuous noise to the discrete columns; their mean KS
  statistic, 0.16, is labeled “Acceptable”.
- The result of
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  carries a `"details"` attribute with two tibbles behind the summary
  rows: one row per column and measure (`column`, `role`, `measure`,
  `value`) and one row per pair of columns and measure (`column_1`,
  `column_2`, `measure`, `real`, `synthetic`, `difference`), so that the
  column or pair behind a mean or a maximum can be read off.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  reports `identical_row_share`, the share of synthetic records that
  hold the values of a real record, next to `real_duplicate_share`, the
  share of real records that the real table itself repeats. A match is
  only evidence of copying when the real table does not hand out that
  combination of values freely, which in clinical tables it often does.
  Matrix and data-frame columns, which the bootstrap and noise methods
  pass through, are compared on each of their columns. When a column
  holds values that cannot be compared exactly, such as a list column,
  both rows are reported as not estimable.
- The `nn_distance_ratio` labels of
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  were two sets of thresholds, chosen by hand, whose top bands were
  called “Good privacy” and “Low” risk. There is now one rule for both
  functions, calibrated by simulation: a synthetic table drawn
  independently of the real one was simulated 100,000 times over five
  shapes of distribution, 1 to 10 columns and 50 to 2,000 records, with
  the 200 sampled records per side of
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
  giving a median ratio of 1.00 and a pooled 5 percent point of 0.79;
  about 0.2 percent of the ratios (0.16 percent, simulation standard
  error 0.01 percent) fell below 0.5. The bands are
  `"typical of independent synthesis"` from 0.8,
  `"closer than independent synthesis"` from 0.5 and
  `"very close to the real records"` below, and none of them says that
  the data are private. [`print()`](https://rdrr.io/r/base/print.html)
  marks the top band `[-]` rather than `[OK]`.
- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  samples up to 200 records per side for `nn_distance_ratio`, the real
  ones first, as
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  does, so that with the same seed the two functions report the same
  ratio and band. It sampled 100 records per side, the synthetic ones
  first, and with 100 records per side 7 percent of independent
  syntheses fell below 0.8. A seeded call now gives another value unless
  the two tables have the same number of rows, at most 100.
- [`print()`](https://rdrr.io/r/base/print.html) of a
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  result marks the risk level “Low” with `[-]`, the neutral mark of the
  top band of the distance ratio, rather than `[OK]`: a low value of
  these diagnostics is not a finding of low risk. The levels themselves
  are unchanged. The help pages of
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  say that their verdict words are reading aids only.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  gains a `holdout` argument for real records kept out of the synthesis.
  Both models are then scored on records neither was fitted to; without
  it, as before, both are scored on the records the synthetic table was
  generated from.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  stops with an error that names any column in `predictors` the real
  table does not have. Both rows used to come back as `NA`.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  gains the columns `status` and `reason`. A model that could not be
  fitted, or a prediction that failed because the training table did not
  hold a factor level, used to give a bare `NA` or stop the call with an
  error.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  no longer passes on the warning that
  [`predict()`](https://rdrr.io/r/stats/predict.html) gives for a
  rank-deficient fit when it reports the row as not estimable, as when
  every predictor is constant in the synthetic table: the `reason`
  column already says why the row was not scored. A row that is scored
  still gives the warning.
- The printed output of
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  gains the new rows. Rows for which no published threshold is known
  carry the label `"-"` and are printed without a verdict word, to four
  significant digits.
- New function
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  for categorical key columns (quasi-identifiers) and an optional
  categorical target. It returns the identity disclosure measures `UiO`,
  `UiS`, `UiOiS` and `repU` (replicated uniques) and the attribute
  disclosure measures `Dorig`, `Dsyn`, `iS`, `DiS`, `DiSCO` and `DiSDiO`
  of Raab, Nowok and Dibben, each as a percentage with its count and
  denominator. The definitions are those of `disclosure()` in ‘synthpop’
  with its default settings, and the tests compare the values with that
  function and with counts made by hand. The two functions do not always
  give the same values: the vignette lists the cases in which ‘synthpop’
  1.9-2 gave other values in our runs, among them a numeric target or
  single key with a value that only one of the two tables holds, where
  this function gave the counts made by hand. A missing value is a
  category of its own, and each distinct value of a numeric column is a
  category; a whole number is the same category whether it is stored as
  an integer, as a double or as text. The function takes a
  `synthetic_data` object or a data frame of synthetic records from any
  tool. It does not group numeric columns and has none of the
  exclusions, checks and correct attribution probabilities of
  ‘synthpop’; the help page lists what the measures do not say: they
  hold for the chosen keys only, and a low value is not a guarantee.
- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md):
  the reason given for a sensitive column that is not numeric now names
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md).
  Nothing else in its output changes.

### Reproducibility

- `compare_methods(seed = )` fixed the synthesis but not the records
  sampled for the distance ratio, so with more than 200 rows that metric
  changed from run to run. The seed now covers both stages, and the
  seeds used are stored in the `"seeds"` attribute of the result.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  gain a `seed` argument.
- A seeded call restores the caller’s RNG state on exit, also after an
  error. `seed` must be `NULL` or a single whole number.

### Documentation

- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md):
  `membership_inference_acc` is described as what it is, the in-sample
  balanced accuracy of a real-versus-synthetic classifier, with the
  thresholds behind its labels. It is not a membership inference attack,
  and like `discriminative_auc` it detects differences in means much
  better than differences in spread or dependence. With equal means it
  can still be well away from 0.5, for example when the tables differ in
  skewness, or when the bootstrap or noise method spreads out a discrete
  column with many records at its mean.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md):
  `r2` is a squared correlation, and without `holdout` both models are
  evaluated on the data the synthetic records were generated from.
- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md):
  a new help section describes the parametric method: the roles of the
  columns, how the latent correlations are estimated, how missing values
  are handled, and what the method does not reproduce (interactions,
  non-monotone relations, structural zeros, any relation between
  missingness and the values).
- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md):
  the help no longer says that the methods protect privacy. It names the
  noise each method adds (normal for bootstrap, Laplace for noise, with
  scale `noise_level` times the column’s standard deviation, not
  calibrated to any privacy budget) and says that numeric columns,
  including integer and 0/1 columns, receive continuous noise and are
  returned as double.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md):
  the help states the band edges behind the `nn_distance_ratio` labels
  and the simulation they come from.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md):
  the cases in which their values differ from those of
  [`synthpop::utility.gen()`](https://rdrr.io/pkg/synthpop/man/utility.gen.html)
  and
  [`synthpop::disclosure()`](https://rdrr.io/pkg/synthpop/man/disclosure.html)
  moved from the help pages to a section of the vignette. It says that
  they describe ‘synthpop’ 1.9-2 called on two data frames, and that the
  differences from `utility.gen()` hold with `print.flag = TRUE`, which
  in that version changes what it fits.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md):
  `correlation_diff` is described as the Frobenius norm divided by
  `p^2`, whose label becomes more lenient as columns are added, and
  `discriminative_auc` as an in-sample AUC that detects differences in
  means much better than differences in spread or dependence. A value
  near 0.5 is no longer said to mean that the tables are
  indistinguishable. The help gives the thresholds behind its labels and
  says that, with equal means, tables that differ in skewness can still
  move it away from 0.5.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md):
  the help names the three statuses a row can carry and says that a 0/1
  outcome perturbed by the bootstrap or noise method can make the
  synthetic fit fail. It also says that factor and character columns
  named in `predictors` enter both models as dummy variables, and that
  the synthetic row fails when the synthetic table lacks a level that
  the evaluation records hold.
- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md),
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
  and the reference index of the site no longer say that the privacy
  diagnostics assess re-identification risk. They are described as what
  is computed: heuristic diagnostics of how close the synthetic records
  are to the real ones, not an estimate of the probability that a person
  can be re-identified.
- README: the short workflow example passed a categorical column to
  `sensitive_cols` of
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md),
  which assesses numeric columns only and listed it as not estimable.
  The example now passes a numeric column and calls
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  for the categorical one.
- README: the claim that no CRAN package combines generation, privacy
  assessment and downstream model fidelity is gone, and the `synthpop`
  row of the comparison table says what `synthpop` does, including
  `utility.gen()`, `utility.tab()`, `compare()` and `disclosure()`.
- Vignette: the validation section shows the new metrics and the
  per-column and per-pair details on the example table, and the model
  fidelity section shows a run with records held out of the synthesis.
- README and vignette: the privacy metrics are presented as diagnostics,
  a distance ratio above 1 is no longer described as absence of leakage,
  and the discriminative AUC is no longer said to show that the tables
  are indistinguishable. The README sentence on `status` and `reason`
  names the functions that report them.
- The example table of the vignette had five independent columns. It now
  has dependent ones, and the vignette prints the outcome rate by
  treatment arm and the correlations for the real and the synthetic
  table.
- The title is now “Synthetic Clinical Data with Utility and Disclosure
  Diagnostics”. The Description, the package help page, the README, the
  vignette and the citation no longer say that the package reduces
  re-identification risk or serves privacy-aware data sharing; they say
  that its privacy and disclosure measures are heuristic diagnostics,
  not privacy guarantees. The section of the site’s reference index on
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`disclosure_risk()`](https://cuiweig.github.io/syntheticdata/reference/disclosure_risk.md)
  is now called “Disclosure Diagnostics”.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
  README and vignette: `pmse` is no longer called the general utility
  measure. They say that its propensity model has main effects only and
  so cannot see a change in the association between columns.
- README: the opening says what the package does and for whom, and lists
  what it is not intended for. The comparison table describes `synthpop`
  as a package for confidential microdata in general and gains rows,
  with links to CRAN, for `flexsynth`, `rsdv`, `SynthesizerPlus`,
  `synthesizer`, `arf`, `riskutility`, `dataganger`, `tidysynthesis` and
  `sdcMicro`.
- README: the main figure, drawn with an earlier version on another data
  set, is gone. Figure 1 and the numbers in its caption were redrawn
  with this version, and its bars no longer carry colors for a verdict.
  The script that draws it, `inst/scripts/gen_figures.R`, is no longer
  part of the built package and stays in the GitHub repository.

## syntheticdata 0.1.1

- Not released on CRAN; its changes reach CRAN with 0.1.2.

## syntheticdata 0.1.0

CRAN release: 2026-04-02

- Released on CRAN on 2 April 2026.
- Initial release.
- [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md):
  Parametric (Gaussian copula), bootstrap with noise injection, and
  Laplace noise perturbation methods.
- [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md):
  Distributional similarity (KS), correlation preservation,
  discriminative accuracy (AUC), and nearest-neighbor privacy ratio.
- [`compare_methods()`](https://cuiweig.github.io/syntheticdata/reference/compare_methods.md):
  Benchmark all three synthesis methods on the same dataset.
- [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md):
  Re-identification risk assessment via nearest-neighbor distance ratio,
  membership inference, and attribute disclosure.
- [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md):
  Train-on-synthetic, test-on-real predictive performance comparison.
