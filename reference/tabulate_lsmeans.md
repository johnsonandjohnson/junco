# Tabulation of Least Square Means Results

**\[stable\]**

These functions can be used to produce tables from LS means, e.g. from
[`fit_mmrm_j()`](https://johnsonandjohnson.github.io/junco/reference/fit_mmrm_j.md)
or
[`fit_ancova()`](https://johnsonandjohnson.github.io/junco/reference/fit_ancova.md).

## Usage

``` r
# S3 method for class 'tern_model'
tidy(x, ...)

s_lsmeans(
  df,
  .in_ref_col,
  alternative = c("two.sided", "less", "greater"),
  show_relative = c("reduction", "increase")
)

a_lsmeans(
  df,
  ref_path,
  .spl_context,
  ...,
  .stats = NULL,
  .formats = NULL,
  .labels = NULL,
  .indent_mods = NULL
)
```

## Arguments

- x:

  (`numeric`)  
  vector of numbers we want to analyze.

- ...:

  additional arguments for the lower level functions.

- df:

  (`data.frame`)  
  data set containing all analysis variables.

- .in_ref_col:

  (`logical`)  
  `TRUE` when working with the reference level, `FALSE` otherwise.

- alternative:

  (`string`)  
  whether `two.sided`, or one-sided `less` or `greater` p-value should
  be displayed.

- show_relative:

  (`string`)  
  should the 'reduction' (`control - treatment`, default) or the
  'increase' (`treatment - control`) be shown for the relative change
  from baseline?

- ref_path:

  (`character`)  
  global reference group specification, see
  [`get_ref_info()`](https://johnsonandjohnson.github.io/junco/reference/get_ref_info.md).

- .spl_context:

  (`data.frame`)  
  gives information about ancestor split states that is passed by
  `rtables`.

- .stats:

  (`character`)  
  statistics to select for the table.

- .formats:

  (named `character` or `list`)  
  formats for the statistics. See Details in `analyze_vars` for more
  information on the `'auto'` setting.

- .labels:

  (named `character`)  
  labels for the statistics (without indent).

- .indent_mods:

  (named `integer`)  
  indent modifiers for the labels. Defaults to 0, which corresponds to
  the unmodified default behavior. Can be negative.

## Value

- For `s_lsmeans()`, a list containing the same statistics returned by
  `tern.mmrm::s_mmrm_lsmeans()`, with the additional `diff_mean_est_ci`
  three-elements statistic.

- For `a_lsmeans()`, a `VertalRowsSection` as returned by
  [`rtables::in_rows()`](https://insightsengineering.github.io/rtables/latest-tag/reference/in_rows.html).

## Functions

- `tidy(tern_model)`: Helper method (for
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)) to
  prepare a `data.frame` from an `tern_model` object containing the
  least-squares means and contrasts.

- `s_lsmeans()`: Statistics function which extracts estimates from a
  tidied least-squares means data frame.

- `a_lsmeans()`: Formatted Analysis function to be used as `afun`

## Note

These functions have been forked from the `tern.mmrm` package.
Additional features are:

- Additional `ref_path` argument for `tern.mmrm::summarize_lsmeans()`.

- The function is more general in that it also works for LS means
  results from ANCOVA

- Additional statistic `diff_mean_est_ci` is returned

- P-value sidedness can be chosen

## Examples

``` r
fit <- fit_mmrm_j(
  vars = list(
    response = "FEV1",
    covariates = c("RACE", "SEX"),
    id = "USUBJID",
    arm = "ARMCD",
    visit = "AVISIT"
  ),
  data = mmrm::fev_data,
  cor_struct = "unstructured",
  weights_emmeans = "equal"
)

df <- broom::tidy(fit)
df
#>   AVISIT ARMCD  lsm_est    lsm_se   lsm_df lsm_ci_lwr lsm_ci_upr lsm_n
#> 1   VIS1   PBO 33.33186 0.7553974 148.1457   31.83912   34.82461    68
#> 2   VIS1   TRT 37.10609 0.7625875 143.1765   35.59871   38.61348    66
#> 3   VIS2   PBO 38.17145 0.6117319 147.0330   36.96253   39.38037    69
#> 4   VIS2   TRT 41.90375 0.6023487 143.4844   40.71313   43.09438    71
#> 5   VIS3   PBO 43.67397 0.4617621 129.8027   42.76042   44.58753    71
#> 6   VIS3   TRT 46.75452 0.5086319 130.1341   45.74826   47.76078    58
#> 7   VIS4   PBO 48.38576 1.1886495 134.0814   46.03483   50.73669    67
#> 8   VIS4   TRT 52.78422 1.1877596 132.6244   50.43481   55.13362    67
#>   contr_est  contr_se contr_df contr_ci_lwr contr_ci_upr contr_t_stat
#> 1        NA        NA       NA           NA           NA           NA
#> 2  3.774230 1.0741470 145.5520     1.651290     5.897170     3.513700
#> 3        NA        NA       NA           NA           NA           NA
#> 4  3.732304 0.8588564 145.2771     2.034836     5.429771     4.345667
#> 5        NA        NA       NA           NA           NA           NA
#> 6  3.080545 0.6896245 130.9280     1.716296     4.444793     4.466988
#> 7        NA        NA       NA           NA           NA           NA
#> 8  4.398457 1.6805453 133.3887     1.074493     7.722422     2.617280
#>     contr_pval contr_pval_less contr_pval_greater contr_relative_reduc
#> 1           NA              NA                 NA                   NA
#> 2 5.891481e-04       0.9997054       2.945740e-04          -0.11323190
#> 3           NA              NA                 NA                   NA
#> 4 2.594462e-05       0.9999870       1.297231e-05          -0.09777736
#> 5           NA              NA                 NA                   NA
#> 6 1.697047e-05       0.9999915       8.485234e-06          -0.07053502
#> 7           NA              NA                 NA                   NA
#> 8 9.886854e-03       0.9950566       4.943427e-03          -0.09090396
#>   conf_level      mse       df
#> 1       0.95 40.55366 145.5520
#> 2       0.95 40.55366 145.5520
#> 3       0.95 26.57148 145.2771
#> 4       0.95 26.57148 145.2771
#> 5       0.95 14.89785 130.9280
#> 6       0.95 14.89785 130.9280
#> 7       0.95 95.55684 133.3887
#> 8       0.95 95.55684 133.3887

s_lsmeans(df[8, ], .in_ref_col = FALSE)
#> $n
#> [1] 67
#> 
#> $adj_mean_se
#> [1] 52.78422  1.18776
#> 
#> $adj_mean_ci
#> [1] 50.43481 55.13362
#> attr(,"label")
#> [1] "Adjusted Mean 95% CI"
#> 
#> $adj_mean_est_ci
#> [1] 52.78422 50.43481 55.13362
#> attr(,"label")
#> [1] "Adjusted Mean (95% CI)"
#> 
#> $diff_mean_se
#> [1] 4.398457 1.680545
#> 
#> $diff_mean_ci
#> [1] 1.074493 7.722422
#> attr(,"label")
#> [1] "Difference in Adjusted Means 95% CI"
#> 
#> $diff_mean_est_ci
#> [1] 4.398457 1.074493 7.722422
#> attr(,"label")
#> [1] "Difference in Adjusted Means (95% CI)"
#> 
#> $change
#> [1] -0.09090396
#> attr(,"label")
#> [1] "Relative Reduction (%)"
#> 
#> $p_value
#> [1] 0.009886854
#> attr(,"label")
#> [1] "2-sided p-value"
#> 
s_lsmeans(
  df[8, ],
  .in_ref_col = FALSE, alternative = "greater", show_relative = "increase"
)
#> $n
#> [1] 67
#> 
#> $adj_mean_se
#> [1] 52.78422  1.18776
#> 
#> $adj_mean_ci
#> [1] 50.43481 55.13362
#> attr(,"label")
#> [1] "Adjusted Mean 95% CI"
#> 
#> $adj_mean_est_ci
#> [1] 52.78422 50.43481 55.13362
#> attr(,"label")
#> [1] "Adjusted Mean (95% CI)"
#> 
#> $diff_mean_se
#> [1] 4.398457 1.680545
#> 
#> $diff_mean_ci
#> [1] 1.074493 7.722422
#> attr(,"label")
#> [1] "Difference in Adjusted Means 95% CI"
#> 
#> $diff_mean_est_ci
#> [1] 4.398457 1.074493 7.722422
#> attr(,"label")
#> [1] "Difference in Adjusted Means (95% CI)"
#> 
#> $change
#> [1] 0.09090396
#> attr(,"label")
#> [1] "Relative Increase (%)"
#> 
#> $p_value
#> [1] 0.004943427
#> attr(,"label")
#> [1] "1-sided p-value (greater)"
#> 

dat_adsl <- mmrm::fev_data |>
  dplyr::select(USUBJID, ARMCD) |>
  unique()

basic_table() |>
  split_cols_by("ARMCD") |>
  add_colcounts() |>
  split_rows_by("AVISIT") |>
  analyze(
    "AVISIT",
    afun = a_lsmeans,
    show_labels = "hidden",
    na_str = tern::default_na_str(),
    extra_args = list(
      .stats = c(
        "n",
        "adj_mean_se",
        "adj_mean_ci",
        "diff_mean_se",
        "diff_mean_ci"
      ),
      .labels = c(
        adj_mean_se = "Adj. LS Mean (Std. Error)",
        adj_mean_ci = "95% CI",
        diff_mean_ci = "95% CI"
      ),
      .formats = c(adj_mean_se = jjcsformat_xx("xx.x (xx.xx)")),
      alternative = "greater",
      ref_path = c("ARMCD", fit$ref_level)
    )
  ) |>
  build_table(
    df = broom::tidy(fit),
    alt_counts_df = dat_adsl
  )
#>                                            PBO              TRT      
#>                                          (N=105)           (N=95)    
#> —————————————————————————————————————————————————————————————————————
#> VIS1                                                                 
#>   n                                         68               66      
#>   Adj. LS Mean (Std. Error)            33.3 (0.76)      37.1 (0.76)  
#>     95% CI                            (31.84, 34.82)   (35.60, 38.61)
#>   Difference in Adjusted Means (SE)                     3.77 (1.074) 
#>     95% CI                                              (1.65, 5.90) 
#> VIS2                                                                 
#>   n                                         69               71      
#>   Adj. LS Mean (Std. Error)            38.2 (0.61)      41.9 (0.60)  
#>     95% CI                            (36.96, 39.38)   (40.71, 43.09)
#>   Difference in Adjusted Means (SE)                     3.73 (0.859) 
#>     95% CI                                              (2.03, 5.43) 
#> VIS3                                                                 
#>   n                                         71               58      
#>   Adj. LS Mean (Std. Error)            43.7 (0.46)      46.8 (0.51)  
#>     95% CI                            (42.76, 44.59)   (45.75, 47.76)
#>   Difference in Adjusted Means (SE)                     3.08 (0.690) 
#>     95% CI                                              (1.72, 4.44) 
#> VIS4                                                                 
#>   n                                         67               67      
#>   Adj. LS Mean (Std. Error)            48.4 (1.19)      52.8 (1.19)  
#>     95% CI                            (46.03, 50.74)   (50.43, 55.13)
#>   Difference in Adjusted Means (SE)                     4.40 (1.681) 
#>     95% CI                                              (1.07, 7.72) 
```
