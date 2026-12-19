# Generate synthetic data from a real dataset

Creates a synthetic version of the input data that preserves marginal
distributions and pairwise correlations.

## Usage

``` r
synthesize(
  data,
  method = c("parametric", "bootstrap", "noise"),
  n = nrow(data),
  noise_level = 0.1,
  seed = NULL,
  retain_real = TRUE,
  strata = NULL
)
```

## Arguments

- data:

  A data frame of real clinical data.

- method:

  Synthesis method:

  - `"parametric"` (default): a Gaussian copula for continuous, binary
    and ordinal columns, with the observed distribution of each column
    as its margin; see the section on the parametric method. Columns may
    have missing values. Stops with an error if a column has nothing but
    missing values, if a column has a type the method does not handle,
    or if there are numeric columns and fewer than two rows.

  - `"bootstrap"`: draws real rows with replacement and adds normal
    noise to the numeric columns.

  - `"noise"`: draws real rows with replacement and adds Laplace noise
    to the numeric columns; categorical columns are copied. The noise is
    not calibrated to any privacy budget.

- n:

  Number of synthetic records, a whole number of zero or more. Default:
  same as input. Must be zero if `data` has no rows.

- noise_level:

  Scale of the noise that the `"bootstrap"` and `"noise"` methods add to
  a numeric column, relative to the column's standard deviation:
  `noise_level` times that standard deviation is the standard deviation
  of the normal noise for `"bootstrap"` and the scale of the Laplace
  noise for `"noise"`. A single finite number of zero or more. Default
  0.1.

- seed:

  Random seed for reproducibility: `NULL` or a single whole number. If
  non-NULL, the global RNG state is saved before and restored after
  synthesis, also when synthesis fails, so that calling code is not
  affected. The parametric method then draws its random numbers from a
  stream of its own, seeded with one integer drawn after
  `set.seed(seed)`, so that it does not reuse the random numbers of a
  table simulated after `set.seed(seed)`. With `NULL` the current RNG
  stream is used and advanced; a call to
  [`set.seed()`](https://rdrr.io/r/base/Random.html) just before, with
  the seed a table was simulated from, makes the parametric method reuse
  that table's random numbers.

- retain_real:

  If `TRUE` (the default), the returned object keeps a full copy of
  `data` in `$real`, which
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md),
  [`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
  and
  [`model_fidelity()`](https://cuiweig.github.io/syntheticdata/reference/model_fidelity.md)
  then use. Set to `FALSE` to get an object without the real records;
  those functions then need the table through their `real` argument. A
  later release will make `FALSE` the default, so code that relies on
  `$real` should set `retain_real = TRUE`.

- strata:

  For the parametric method: `NULL` (the default) or the names of
  columns that define strata. The table is split by the observed
  combinations of their values and each part is synthesized from its own
  rows, which keeps the association of these columns with all others;
  see the section on the parametric method. An error with the
  `"bootstrap"` and `"noise"` methods.

## Value

A `synthetic_data` object (list) with components: `$synthetic` (tibble
of synthetic records), `$real` (tibble of the original data, present
only if `retain_real = TRUE`), `$method`, `$n_original`, `$n_synthetic`,
`$variables` and `$retains_real`. With the parametric method there is
also `$roles`, a named character vector with the role of each column:
`"continuous"`, `"ordinal"`, `"nominal"`, `"constant"` or `"stratum"`.

## Details

The bootstrap and noise methods keep whole rows, so non-numeric columns
keep their type and their associations; numeric columns, including
integer and 0/1 columns, receive continuous noise and are returned as
double. A warning names the numeric columns whose observed values are
few distinct whole numbers (two, or at most 20 with on average at least
5 observations per value), such as 0/1 indicators, counts and scores,
when noise is added to them. Passed as factors or logical columns, such
columns are copied instead.

## What the returned object contains

With the default `retain_real = TRUE` the object holds the complete real
table. Saving or sending the whole object, for example with
`saveRDS(syn)`, therefore saves or sends the real records too. To pass
on synthetic records only, create the object with `retain_real = FALSE`,
or save `syn$synthetic` on its own.

Leaving out the real table does not make the synthetic table anonymous.
The `"bootstrap"` and `"noise"` methods resample real rows: categorical
values are copied as they are, and with `noise_level = 0` so are the
numeric ones. The `"parametric"` method returns observed values in its
ordinal, nominal and constant columns, and in its continuous columns
values between observed ones, which can coincide with an observed value.
Whether synthetic rows repeat real records has to be checked separately
before release.

The object holds no estimate made from the real table, such as the
latent correlation matrix of the parametric method; `$roles` gives the
role of each column and nothing else.

Column names always come from `data`, and a factor column keeps all its
levels, including levels that no synthetic row uses. Identifiers and
free text should therefore be removed from `data` before synthesis.
Attributes of atomic columns (numeric, integer, character, logical,
factor, `Date`, `POSIXct` and similar), such as variable and value
labels, are not copied: such a column keeps only the attributes its type
needs, such as its class, factor levels and time zone. With the
`"bootstrap"` and `"noise"` methods, list, `POSIXlt`, data-frame and S4
columns are copied with their attributes.

## The parametric method

Each column gets a role, decided from its observed values and reported
in `$roles`:

- `"ordinal"`: logical columns; ordered factors; other factors and
  character columns with two observed values; numbers, dates, date-times
  and time differences with two distinct values, or with at most 20
  distinct values and at least 5 observations per distinct value on
  average. The categories are ordered by value, as `FALSE < TRUE`, by
  the order of the factor levels, or, for character columns, as sorted
  in the C locale.

- `"continuous"`: all other numeric columns, and all other `Date`,
  `POSIXct` and `difftime` columns through the numbers that represent
  them.

- `"nominal"`: unordered factors and character columns with three or
  more observed values.

- `"constant"`: columns with a single observed value, which is returned.

A numeric code with more distinct values than this rule allows is taken
as continuous. To have it treated as ordinal, pass it as an ordered
factor.

Continuous and ordinal columns are joined by a Gaussian copula: each is
taken to be a monotone function of a latent standard normal variable,
and the latent variables are jointly normal. The latent correlation of
each pair of columns is estimated from the rows in which both are
observed. For two continuous columns it is the Pearson correlation of
their normal scores, `qnorm(rank / (n + 1))` with average ranks for
ties. For an ordinal and a continuous column it is the polyserial
correlation, computed with the normal scores of the continuous column
standardized to mean 0 and variance 1, and for two ordinal columns the
polychoric correlation (the tetrachoric correlation for two binary
columns), both by two-step maximum likelihood: the thresholds come from
the cumulative proportions of the ordinal column, and the correlation is
then found in the interval from -0.999 to 0.999 (Olsson 1979; Olsson,
Drasgow and Dorans 1982). The estimation uses no random numbers. A pair
with fewer than 10 rows observed together, or with a column that is
constant in those rows, gets the correlation 0 and is named in a
warning. If the matrix of pairwise estimates is not positive definite,
its eigenvalues are raised to a small positive value and it is rescaled
to unit diagonal; a message gives the largest change of an entry if that
exceeds 0.02.

Synthetic rows are drawn from the multivariate normal distribution with
this correlation matrix and transformed column by column. A continuous
column is drawn through the quantiles of its observed values
([`quantile()`](https://rdrr.io/r/stats/quantile.html) with `type = 7`)
and rounded to whole numbers if all observed values are whole. An
ordinal column takes the category whose interval of cumulative
proportions contains the drawn probability. Columns come back in their
type and class: integer, double, logical, character, factor with the
same levels and order, `Date`, `POSIXct` with its time zone, `difftime`
with its units. Numeric columns of another class come back as plain
numbers. Columns of other types (list, data-frame and matrix columns,
`POSIXlt`, complex and raw vectors, S4 objects) are an error.

Nominal columns stay outside the copula. Each is drawn from its observed
frequencies, independently of every other column, so its associations
with other columns are not reproduced; a message names these columns.
Naming such a column in `strata` keeps its associations.

With `strata`, the table is split by the observed combinations of the
named columns, where a missing value counts as a value of its own. The
number of synthetic rows of each stratum is drawn from a multinomial
distribution with the observed shares, each stratum is synthesized from
its own rows as described above (with the roles decided from the whole
table and the stratum columns constant), and the rows are returned in
random order. The stratum columns are only copied, so they can be
vectors of any type. A column without an observed value in a stratum is
missing in all synthetic rows of that stratum. A stratum with a single
row is an error. Strata with fewer than 30 rows give a warning:
correlations estimated from so few rows are unstable, and the synthetic
values stay close to the observed ones.

Missing values are allowed in every column. Each synthetic row takes the
pattern of missing values of one real row, drawn with replacement
(within the stratum, if there are strata) and independently of the
synthetic values. This keeps the rate of missing values of each column
and which columns are missing together. Correlations are estimated from
pairwise complete rows, which is appropriate when values are missing
completely at random. Any relation between missingness and the values is
not reproduced.

What the method does not do:

- It reproduces pairwise monotone association only: no interactions and
  no non-monotone relations.

- A combination of values that never occurs in the real table (a
  structural zero) can occur in the synthetic one, as with any Gaussian
  copula.

- Ordinal columns and rounded whole-number columns return observed
  values or values between observed ones, so values of rare categories
  and extreme values of the real table can reappear in the synthetic
  one.

- For a seeded call, the result differs from that of versions up to
  0.1.1, which fitted the copula to the numeric columns only, treated
  0/1 columns as continuous and drew every other column on its own.

## References

Jordon J, et al. (2022). Synthetic Data – what, why and how? *arXiv
preprint* arXiv:2205.03257.
[doi:10.48550/arXiv.2205.03257](https://doi.org/10.48550/arXiv.2205.03257)

Olsson U (1979). Maximum likelihood estimation of the polychoric
correlation coefficient. *Psychometrika*, 44(4):443–460.
[doi:10.1007/BF02296207](https://doi.org/10.1007/BF02296207)

Olsson U, Drasgow F, Dorans NJ (1982). The polyserial correlation
coefficient. *Psychometrika*, 47(3):337–347.
[doi:10.1007/BF02294164](https://doi.org/10.1007/BF02294164)

## Examples

``` r
set.seed(42)
real <- data.frame(
  age = rnorm(200, 65, 10),
  sbp = rnorm(200, 130, 20),
  sex = sample(c("M", "F"), 200, replace = TRUE),
  outcome = rbinom(200, 1, 0.3)
)
# `syn` keeps the real table in `syn$real`; the print-out says so.
syn <- synthesize(real, method = "parametric", seed = 42)
syn
#> 
#> ── Synthetic data (parametric) 
#> 200 real -> 200 synthetic records
#> Variables: age, sbp, sex, outcome
#> Column roles: 2 continuous, 2 ordinal
#> ! Real data retained in `$real`: do not share this object as it is.

# An object that can be passed on: synthetic records only.
shareable <- synthesize(real, method = "parametric", seed = 42,
                        retain_real = FALSE)
names(shareable)
#> [1] "synthetic"    "method"       "n_original"   "n_synthetic"  "variables"   
#> [6] "retains_real" "roles"       
validate_synthetic(shareable, real = real, seed = 1)
#> 
#> ── Synthetic data validation 
#> ks_statistic_mean: 0.05 (Good fidelity)
#> tvd_mean: 0.025
#> correlation_diff: 0.0201 (Excellent)
#> correlation_max_diff: 0.1003
#> pair_tvd_max: 0.05
#> discriminative_auc: 0.5305 (Indistinguishable)
#> pmse: 0.0007692
#> pmse_ratio: 0.6153
#> nn_distance_ratio: 0.9192 (typical of independent synthesis)
#> identical_row_share: 0
#> real_duplicate_share: 0

# Roles of the columns under the parametric method. `sex` and
# `outcome` have two values each and enter the copula as ordinal.
syn$roles
#>          age          sbp          sex      outcome 
#> "continuous" "continuous"    "ordinal"    "ordinal" 

# A column with three or more unordered categories is drawn on its
# own unless it is named in `strata`.
real$site <- sample(c("A", "B", "C"), 200, replace = TRUE)
real$sbp <- real$sbp + 15 * (real$site == "C")
by_site <- synthesize(real, seed = 42, strata = "site",
                      retain_real = FALSE)
by_site$roles
#>          age          sbp          sex      outcome         site 
#> "continuous" "continuous"    "ordinal"    "ordinal"    "stratum" 
tapply(real$sbp, real$site, mean)
#>        A        B        C 
#> 127.9151 131.3801 146.5102 
tapply(by_site$synthetic$sbp, by_site$synthetic$site, mean)
#>        A        B        C 
#> 128.3106 131.4137 147.8917 
```
