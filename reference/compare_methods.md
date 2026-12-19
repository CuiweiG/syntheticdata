# Compare multiple synthesis methods

Runs all three synthesis methods on the same data and returns a
comparative validation table.

## Usage

``` r
compare_methods(data, n = nrow(data), seed = NULL, strata = NULL)
```

## Arguments

- data:

  A data frame of real data.

- n:

  Number of synthetic records. Default: same as input.

- seed:

  Random seed: `NULL` or a single whole number. It is passed to
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  for each method, and a second seed derived from it is passed to
  [`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md).
  If non-NULL, the whole table is the same wherever the RNG stream
  stands at the time of the call, for a given generator
  ([`RNGkind()`](https://rdrr.io/r/base/Random.html)), and the RNG state
  is restored afterward. With `NULL` the current RNG stream is used and
  advanced.

- strata:

  `NULL` (the default) or the names of columns that define strata,
  passed to
  [`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
  for the parametric method, which then synthesizes each stratum from
  its own rows. Naming an unordered categorical column here keeps its
  associations with the other columns. The bootstrap and noise methods
  resample whole rows, which keeps these associations anyway, and are
  run without `strata`.

## Value

A `method_comparison` object (tibble) with columns: `method`, `metric`,
`value`, `interpretation`, `status`, `reason` and `n`, as described in
[`validate_synthetic()`](https://cuiweig.github.io/syntheticdata/reference/validate_synthetic.md).
Metrics that could not be estimated for a method stay in the table with
`value = NA`. The seeds used are stored in the `"seeds"` attribute, a
list with elements `synthesis` and `validation`.

## Details

The warnings and messages of
[`synthesize()`](https://cuiweig.github.io/syntheticdata/reference/synthesize.md)
are passed on. In particular, the bootstrap and noise methods each warn
when they add continuous noise to numeric columns of few distinct whole
numbers, such as 0/1 indicators, counts and scores; such columns are
compared as the non-integer columns these methods return. Passed as
factors or logical columns, they are copied by these two methods
instead.

## References

Jordon J, et al. (2022). Synthetic Data – what, why and how? *arXiv
preprint* arXiv:2205.03257.
[doi:10.48550/arXiv.2205.03257](https://doi.org/10.48550/arXiv.2205.03257)

## Examples

``` r
set.seed(42)
real <- data.frame(x = rnorm(100), y = rnorm(100))
compare_methods(real, seed = 42)
#> 
#> ── Synthesis method comparison 
#> # A tibble: 33 × 7
#>    method     metric                    value interpretation status reason     n
#>  * <chr>      <chr>                     <dbl> <chr>          <chr>  <chr>  <int>
#>  1 parametric ks_statistic_mean     0.05      Good fidelity  ok     NA       100
#>  2 parametric tvd_mean             NA         Not estimated  not_e… no ca…     0
#>  3 parametric correlation_diff      0.0141    Excellent      ok     NA       100
#>  4 parametric correlation_max_diff  0.0983    -              ok     NA       100
#>  5 parametric pair_tvd_max         NA         Not estimated  not_e… fewer…     0
#>  6 parametric discriminative_auc    0.504     Indistinguish… ok     NA       200
#>  7 parametric pmse                  0.0000423 -              ok     NA       200
#>  8 parametric pmse_ratio            0.0339    -              ok     NA       200
#>  9 parametric nn_distance_ratio     0.899     typical of in… ok     NA       100
#> 10 parametric identical_row_share   0         -              ok     NA       100
#> # ℹ 23 more rows
```
