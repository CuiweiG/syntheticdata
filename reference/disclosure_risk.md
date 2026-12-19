# Disclosure measures for chosen keys and a target

Computes the identity and attribute disclosure measures of Raab, Nowok
and Dibben (2024) for a set of key columns (quasi-identifiers) and,
optionally, one target column: replicated uniques (`repU`) and DiSCO,
with the measures from the real data that are reported beside them
(`UiO` and `Dorig`) and the intermediate measures. The definitions are
those of `disclosure()` in the 'synthpop' package with its default
settings. The tests of this package compare the values with that
function and with counts made by hand; the vignette lists the cases in
which the two functions gave different values.

## Usage

``` r
disclosure_risk(x, keys, target = NULL, real = NULL)
```

## Arguments

- x:

  A `synthetic_data` object from
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md),
  or a data frame of synthetic records made by any tool.

- keys:

  Character vector naming the key columns: what someone who looks for a
  person in the data is assumed to know about that person. The columns
  must be in both tables.

- target:

  Name of one column, not among `keys`, whose value such a person would
  want to learn. With `NULL`, the default, only the identity measures
  are returned.

- real:

  The real data. Needed if `x` is a data frame or was created with
  `retain_real = FALSE`; columns are matched by name.

## Value

A `disclosure_assessment` object (tibble) with one row per measure and
columns:

- `measure`: the name used by 'synthpop';

- `type`: `"identity"` or `"attribute"`;

- `percent`: `100 * count / n`;

- `count`: number of records that meet the condition;

- `n`: number of records in the table the percentage refers to;

- `table`: `"real"` or `"synthetic"`, the table whose records are
  counted;

- `description`: the condition in words.

The attributes `"keys"` and `"target"` hold the two arguments.

## Details

Every column is read as categorical. Values are compared by their text
form, as given by
[`as.character()`](https://rdrr.io/r/base/character.html), so a factor
in one table matches a character column in the other, and each distinct
value of a numeric column is a category of its own. One kind of number
is written in another way: a finite whole number below 1e15 in absolute
value is written without an exponent, so the integer `100000L`, the
double `100000` (for which
[`as.character()`](https://rdrr.io/r/base/character.html) gives
`"1e+05"`) and the label `"100000"` are one category. Any other number
is compared by its
[`as.character()`](https://rdrr.io/r/base/character.html) text, which
keeps 15 significant digits, so two numbers that are equal when rounded
to 15 significant digits, such as `0.1 + 0.2` and `0.3`, are one
category; only a number from 1e15 on that
[`as.character()`](https://rdrr.io/r/base/character.html) writes without
an exponent is written as a whole number with all its digits. Text is
compared as it stands: the text value `"1e+05"` is not the same category
as the number `100000`. A numeric column with a class attribute, such as
a date, a date-time or a labeled column from an import package, is left
to [`as.character()`](https://rdrr.io/r/base/character.html) as a whole,
so the rule for whole numbers does not apply to it. `disclosure()` in
'synthpop' also takes each distinct value of a numeric column as a
category when it is not asked to group it, but its values for such a
column can differ from the ones here; see the vignette. A continuous key
should be grouped first, for example with
[`cut()`](https://rdrr.io/r/base/cut.html), with the same breaks in both
tables: ungrouped, nearly every real record is unique and hardly any
synthetic record has the same value, so `UiO` is close to 100 and `repU`
and `DiSCO` are close to 0 whatever the synthetic data hold. The
function does not group columns itself.

A missing value is a category of its own in the keys and in the target,
as with the defaults `usekeysNA = TRUE` and `usetargetNA = TRUE` of
'synthpop'. Records are never dropped.

A key combination is the set of values a record has in the key columns.
The identity measures count key combinations that occur once:

- `UiO`: percentage of real records whose key combination is unique in
  the real data.

- `UiS`: percentage of synthetic records whose key combination is unique
  in the synthetic data.

- `UiOiS`: percentage of real records whose key combination is unique in
  the real data and occurs in the synthetic data.

- `repU`, replicated uniques: percentage of real records whose key
  combination is unique in the real data and unique in the synthetic
  data.

The attribute measures ask what the synthetic data would tell someone
who knows the keys of a real record and looks up the target of the
synthetic records with the same keys:

- `Dorig`: percentage of real records whose key combination has a single
  target value in the real data. This is what the real data themselves
  would disclose, and the value to read `DiSCO` against.

- `Dsyn`: percentage of synthetic records whose key combination has a
  single target value in the synthetic data.

- `iS`: percentage of real records whose key combination occurs in the
  synthetic data.

- `DiS`: percentage of real records whose key combination has a single
  target value in the synthetic data.

- `DiSCO`, disclosive in synthetic, correct in original: percentage of
  real records whose key combination has a single target value in the
  synthetic data, and that value is the record's own.

- `DiSDiO`: percentage of real records that are counted in `DiSCO` and
  whose key combination also has a single target value in the real data.

All percentages have the number of real records as denominator, except
`UiS` and `Dsyn`, which have the number of synthetic records.

What the measures do not say:

- They depend on the keys. Another choice of keys, or coarser or finer
  categories, gives other values, and the function cannot tell which
  columns someone could know. A column left out of `keys` plays no part.

- `repU` says nothing about records whose key combination is not unique
  in the real data, and counts a match on the keys only: the two records
  may differ in every other column.

- `DiSCO` counts a correct value also when it could be guessed without
  the synthetic data, for instance when nearly all records with a key
  value share one target value. 'synthpop' has checks and exclusions for
  such cases (`denom_lim`, `not.targetlev`, `exclude.keys` and others);
  this function has none of them, nor grouping of numeric columns, the
  correct attribution probabilities (`DCAP`, `TCAP`) or several
  synthetic tables in one call.

- A synthetic key combination with different target values is not
  counted, however strongly one value dominates.

- A low value, or a value of zero, is not a guarantee: the measures
  cover one scenario, exact matching on the chosen keys, and no other
  way of learning about a person from the synthetic data.

- They are sample percentages without an interval, and a second
  synthetic table from the same call would give other values.

The values can differ from those of `disclosure()` in 'synthpop' 1.9-2,
for example when only one of the two tables holds some values of the
target or of a single key. The vignette lists the differences found
([`vignette("introduction", package = "syntheticdata")`](https://cuiweig.github.io/syntheticdata/articles/introduction.md)).

## References

Raab, G. M., Nowok, B. and Dibben, C. (2024). Practical privacy metrics
for synthetic data. arXiv:2406.16826. <https://arxiv.org/abs/2406.16826>

## See also

[`privacy_risk()`](https://cuiweig.github.io/syntheticdata/reference/privacy_risk.md)
for distance-based diagnostics on numeric columns,
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md)
for the share of copied records.

## Examples

``` r
set.seed(1)
real <- data.frame(
  sex = sample(c("F", "M"), 200, replace = TRUE),
  age_group = sample(c("18-39", "40-64", "65+"), 200, replace = TRUE),
  region = sample(paste("region", 1:8), 200, replace = TRUE),
  diagnosis = sample(c("A", "B", "C"), 200, replace = TRUE)
)
syn <- synthesize(real, method = "bootstrap", seed = 1)
disclosure_risk(syn, keys = c("sex", "age_group", "region"),
                target = "diagnosis")
#> 
#> ── Disclosure measures 
#> Keys: "sex", "age_group", and "region"
#> Target: "diagnosis"
#> UiO: 2.50% (5 of 200 real records)
#> UiS: 3.50% (7 of 200 synthetic records)
#> UiOiS: 1.50% (3 of 200 real records)
#> repU: 0.00% (0 of 200 real records)
#> Dorig: 7.00% (14 of 200 real records)
#> Dsyn: 25.50% (51 of 200 synthetic records)
#> iS: 99.00% (198 of 200 real records)
#> DiS: 36.50% (73 of 200 real records)
#> DiSCO: 23.50% (47 of 200 real records)
#> DiSDiO: 6.00% (12 of 200 real records)
#> Read repU against UiO.
#> Read DiSCO against Dorig.
#> The values hold for these keys only; a low value is not a guarantee.
```
