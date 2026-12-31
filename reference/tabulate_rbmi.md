# Tabulation of RBMI Results

**\[experimental\]**

Functions that produce tables from RBMI data.

## Usage

``` r
# S3 method for class 'pool'
tidy(x, metadata = c("conf_level", "alternative"), ...)

# S3 method for class 'pool_vardf'
tidy(x, visits, ...)

s_rbmi_lsmeans(df, .in_ref_col, show_relative = c("reduction", "increase"))

a_rbmi_lsmeans(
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

  (`pool` or `pool_vardf`)  
  An object returned by
  [`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html)
  (for `tidy.pool()`) or
  [`rbmi_pool()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_pool.md)
  (for `tidy.pool_vardf()`).

- metadata:

  (`character` or `NULL`)  
  Metadata fields to append as columns. If not `NULL`, must be a unique
  subset of {`"conf_level"`, `"alternative"`, `"pooling_method"`,
  `"rubin_df_method"`, `"N_imputed"`}.

- ...:

  Additional arguments required by the
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) generic but
  currently ignored.

- visits:

  (`character`)  
  All visit levels. These cannot be reliably inferred from `x`.

- df:

  (`data.frame`)  
  input with LS means results.

- .in_ref_col:

  (`flag`)  
  whether reference column is specified.

- show_relative:

  (`string`)  
  'reduction' if (`control - treatment`, default) or 'increase'
  (`treatment - control`) of relative change from baseline?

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

- `tidy.pool()` returns a `data.frame` with one row per combination of
  `visit`, `group`, `group_level_1`, and `group_level_2`, sorted by
  `visit`, `group`, `group_level_1`, and `group_level_2` (with `NA`
  values placed last). It contains:

  - Grouping columns: `visit`, `group`, `group_level_1`,
    `group_level_2`.

  - LS mean statistics: `lsm_est`, `lsm_se`, `lsm_ci_lwr`, `lsm_ci_upr`,
    `lsm_pval`.

  - Contrast statistics: `contr_est`, `contr_se`, `contr_ci_lwr`,
    `contr_ci_upr`, `contr_pval`.

  - Derived statistics: `contr_relative_reduc` (ratio of contrast
    estimate to reference LS mean estimate).

  - Optional metadata columns (if requested via `metadata`):
    `conf_level`, `alternative`, `pooling_method`, `rubin_df_method`,
    `N_imputed`.

&nbsp;

- `tidy.pool_vardf()` returns a `data.frame` containing the pooled
  analysis results from
  [`rbmi_pool()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_pool.md).

&nbsp;

- `s_rbmi_lsmeans()` returns a list of statistics extracted from a
  tidied LS means data frame.

## Functions

- `tidy(pool)`: Specific method for
  [`generics::tidy()`](https://generics.r-lib.org/reference/tidy.html)
  (re-exported by
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)) to
  extract and reshape pooled results from
  [`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html)
  into a wide `data.frame`. Combines least-squares (LS) means, treatment
  contrasts, relative reduction estimates, and optional pooling metadata
  across visits.

- `tidy(pool_vardf)`: Specific method for
  [`generics::tidy()`](https://generics.r-lib.org/reference/tidy.html)
  (re-exported by
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)) to
  extract and reshape pooled results from
  [`rbmi_pool()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_pool.md)
  into a wide `data.frame`. Combines least-squares (LS) means, treatment
  contrasts, relative reduction estimates, and optional variance
  elements and degrees-of-freedom components across visits.

- `s_rbmi_lsmeans()`: Statistics function which is extracting estimates
  from a tidied RBMI results data frame.

- `a_rbmi_lsmeans()`: Formatted Analysis function which is used as
  `afun`.

## Examples

``` r
library(rbmi)
#> 
#> Attaching package: ‘rbmi’
#> The following object is masked from ‘package:junco’:
#> 
#>     make_rbmi_cluster

dat <- expand_locf(
  antidepressant_data,
  PATIENT = levels(antidepressant_data$PATIENT),
  VISIT = levels(antidepressant_data$VISIT),
  vars = c("BASVAL", "THERAPY"),
  group = "PATIENT",
  order = c("PATIENT", "VISIT")
)

vars <- set_vars(
  outcome = "CHANGE",
  visit = "VISIT",
  subjid = "PATIENT",
  group = "THERAPY",
  covariates = c("BASVAL*VISIT", "THERAPY*VISIT")
)

drawObj <- draws(
  data = dat,
  vars = vars,
  method = method_approxbayes(),
  quiet = TRUE
)

imputeObj <- impute(
  drawObj,
  references = c("DRUG" = "PLACEBO", "PLACEBO" = "PLACEBO")
)

anaObj <- analyse(
  imputeObj,
  vars = set_vars(
    subjid = "PATIENT",
    outcome = "CHANGE",
    visit = "VISIT",
    group = "THERAPY",
    covariates = "BASVAL"
  )
)

poolObj <- pool(anaObj)
poolObj
#> 
#> Pool Object
#> -----------
#> Number of Results Combined: 20
#> Method: rubin
#> Confidence Level: 0.95
#> Alternative: two.sided
#> 
#> Results:
#> 
#>   ==================================================
#>    parameter   est     se     lci     uci     pval  
#>   --------------------------------------------------
#>      trt_4    -0.092  0.683  -1.439  1.256   0.893  
#>    lsm_ref_4  -1.616  0.486  -2.576  -0.656  0.001  
#>    lsm_alt_4  -1.708  0.475  -2.645  -0.77   <0.001 
#>      trt_5     1.41   0.923  -0.414  3.233   0.129  
#>    lsm_ref_5  -4.252  0.661  -5.558  -2.945  <0.001 
#>    lsm_alt_5  -2.842  0.637   -4.1   -1.584  <0.001 
#>      trt_6    2.183   1.005  0.197   4.169   0.031  
#>    lsm_ref_6  -6.345  0.71   -7.747  -4.942  <0.001 
#>    lsm_alt_6  -4.161  0.709  -5.564  -2.758  <0.001 
#>      trt_7     2.79   1.097  0.621   4.959   0.012  
#>    lsm_ref_7  -7.657  0.762  -9.162  -6.152  <0.001 
#>    lsm_alt_7  -4.868  0.801  -6.455  -3.281  <0.001 
#>   --------------------------------------------------
#> 

broom::tidy(poolObj)
#>   visit   group group_level_1 group_level_2   lsm_est    lsm_se lsm_ci_lwr
#> 1     4 THERAPY          DRUG          <NA> -1.615820 0.4862316  -2.575771
#> 2     4 THERAPY       PLACEBO          DRUG -1.707626 0.4749573  -2.645319
#> 3     5 THERAPY          DRUG          <NA> -4.251727 0.6612791  -5.558226
#> 4     5 THERAPY       PLACEBO          DRUG -2.842007 0.6369585  -4.099974
#> 5     6 THERAPY          DRUG          <NA> -6.344614 0.7095902  -7.747050
#> 6     6 THERAPY       PLACEBO          DRUG -4.161324 0.7092540  -5.564382
#> 7     7 THERAPY          DRUG          <NA> -7.657225 0.7617248  -9.162129
#> 8     7 THERAPY       PLACEBO          DRUG -4.867589 0.8006887  -6.454669
#>   lsm_ci_upr     lsm_pval   contr_est  contr_se contr_ci_lwr contr_ci_upr
#> 1 -0.6558685 1.093708e-03          NA        NA           NA           NA
#> 2 -0.7699335 4.262148e-04 -0.09180645 0.6826279   -1.4394968     1.255884
#> 3 -2.9452280 1.572155e-09          NA        NA           NA           NA
#> 4 -1.5840393 1.528824e-05  1.40972034 0.9231362   -0.4138312     3.233272
#> 5 -4.9421779 1.600382e-15          NA        NA           NA           NA
#> 6 -2.7582652 3.419042e-08  2.18329030 1.0046458    0.1970856     4.169495
#> 7 -6.1523217 1.485763e-18          NA        NA           NA           NA
#> 8 -3.2805083 1.848283e-08  2.78963664 1.0968142    0.6207590     4.958514
#>   contr_pval contr_relative_reduc conf_level alternative
#> 1         NA                   NA       0.95   two.sided
#> 2 0.89317724           0.05681725       0.95   two.sided
#> 3         NA                   NA       0.95   two.sided
#> 4 0.12877446          -0.33156418       0.95   two.sided
#> 5         NA                   NA       0.95   two.sided
#> 6 0.03144451          -0.34411712       0.95   two.sided
#> 7         NA                   NA       0.95   two.sided
#> 8 0.01208854          -0.36431429       0.95   two.sided
```
