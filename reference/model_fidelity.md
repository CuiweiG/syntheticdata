# Downstream model fidelity test

Trains a predictive model on synthetic data and evaluates it on real
data. Compares to a model trained on real data (gold standard). Measures
whether synthetic data preserves predictive signal.

## Usage

``` r
model_fidelity(x, outcome, predictors = NULL, real = NULL, holdout = NULL)
```

## Arguments

- x:

  A `synthetic_data` object from
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md).

- outcome:

  Character. Name of the outcome column.

- predictors:

  Character vector (optional). Predictor columns. Default: all other
  numeric columns. Factor and character columns are accepted when named
  here; they enter both models as the dummy variables of their levels.

- real:

  The real data to train the baseline on, and to evaluate both models on
  when `holdout` is not given. Needed only if `x` was created with
  `retain_real = FALSE`; columns are matched by name.

- holdout:

  Real records held out of the synthesis, on which to evaluate both
  models. With `holdout`, neither model is scored on the data it was
  trained on. The function cannot check that these records were in fact
  held out: it is for the caller to split the real table before calling
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  on one part.

## Value

A tibble with columns `train_data`, `metric`, `value`, `status` and
`reason`. For binary outcomes the metric is AUC. An outcome is binary
when all its observed values are 0 or 1, when it is logical, or when it
is a factor or character column with two observed values; `TRUE`, the
later of the two factor levels, or the later of two character values in
sorted order is coded 1. A factor or character outcome with more than
two values is an error. For other numeric outcomes the metric is `r2`,
the squared correlation between predicted and observed values. A row
that could not be scored has `value = NA` with `status = "failed"` (the
fit or the prediction raised an error, with the message in `reason`) or
`status = "not_estimable"` (the quantity is undefined for these data: an
outcome with a single value in the training data, which leaves the model
nothing to learn, fewer than two records with a prediction and an
outcome, a single outcome class in the evaluation data for an AUC, or
constant predictions for an `r2`). A model that is fitted but predicts
the same value for every record gets an AUC of exactly 0.5, the value
for a model that cannot rank the records. The `"bootstrap"` and
`"noise"` methods add continuous noise to a 0/1 outcome column, so the
logistic fit on the synthetic table can fail; it is then reported in
these columns rather than as a bare `NA`.

## Details

Without `holdout`, the real-data baseline uses in-sample evaluation
(train and test on the same real data) to provide an upper bound on
achievable performance. The synthetic-data model is also evaluated on
real data, so the comparison reflects how well the synthetic data
preserves predictive signal.

Without `holdout`, both rows are evaluated on the records the synthetic
data were generated from, so neither is an out-of-sample estimate; with
`holdout`, both are. For continuous outcomes `r2` is a squared
correlation: it ignores bias and scale errors in the predictions and is
not the out-of-sample coefficient of determination.

Rows with a missing predictor or outcome value are left out of the fits
and of the evaluation. A logical outcome counts as 0 for `FALSE` and 1
for `TRUE`, so one table may hold the outcome as a logical column and
another as a 0/1 column; an outcome that is logical in one table and
numeric with values other than 0 and 1 in another is an error. Whether a
numeric outcome is read as binary is decided from its observed values in
both the real and the evaluation table. The classes of a factor or
character outcome are the values observed in the real, the evaluation
and the synthetic table; a logical or numeric column among them adds the
values it holds.

A model fitted to one table cannot score a record whose factor level
that table does not hold. The synthetic table need not hold every level
of a predictor, so the synthetic row can come back as `"failed"` with a
message about new levels while the real row is scored.

## References

Jordon J, et al. (2022). Synthetic Data – what, why and how? *arXiv
preprint* arXiv:2205.03257.
[doi:10.48550/arXiv.2205.03257](https://doi.org/10.48550/arXiv.2205.03257)

## Examples

``` r
set.seed(42)
real <- data.frame(
    x1 = rnorm(200), x2 = rnorm(200),
    y = rbinom(200, 1, 0.3))
syn <- synthesize(real, seed = 42)
model_fidelity(syn, outcome = "y")
#> # A tibble: 2 × 5
#>   train_data metric value status reason
#>   <chr>      <chr>  <dbl> <chr>  <chr> 
#> 1 real       auc    0.577 ok     NA    
#> 2 synthetic  auc    0.560 ok     NA    

# with records held out of the synthesis, neither model is scored on
# the records it was trained on
train <- real[1:150, ]
held <- real[151:200, ]
model_fidelity(synthesize(train, seed = 42), outcome = "y",
               holdout = held)
#> # A tibble: 2 × 5
#>   train_data metric value status reason
#>   <chr>      <chr>  <dbl> <chr>  <chr> 
#> 1 real       auc    0.520 ok     NA    
#> 2 synthetic  auc    0.509 ok     NA    
```
