# Pairwise Cox proportional hazards analysis with a reference path

A formatted analysis function adapting
[`tern::a_coxph_pairwise()`](https://pharmaverse.github.io/tern/latest-tag/reference/survival_coxph_pairwise.html)
to use a global reference column specified by `ref_path`. This allows
comparisons across stacked column headers.

## Usage

``` r
a_coxph_pairwise_j(df, .var, .df_row = NULL, .spl_context, ref_path, ...)
```

## Arguments

- df:

  (`data.frame`)  
  data set containing all analysis variables.

- .var:

  (`string`)  
  single variable name that is passed by `rtables` when requested by a
  statistics function.

- .df_row:

  (`data.frame` or `NULL`)  
  data for the current row, supplied by `rtables` for automatic
  formatting.

- .spl_context:

  (`data.frame`)  
  gives information about ancestor split states that is passed by
  `rtables`.

- ref_path:

  (`character`)  
  global reference group specification, see
  [`get_ref_info()`](https://johnsonandjohnson.github.io/junco/reference/get_ref_info.md).

- ...:

  Additional arguments passed to
  [`tern::a_coxph_pairwise()`](https://pharmaverse.github.io/tern/latest-tag/reference/survival_coxph_pairwise.html),
  including `is_event`, `strata`, `control`, and formatting options.

## Value

Please see
[`tern::a_coxph_pairwise()`](https://pharmaverse.github.io/tern/latest-tag/reference/survival_coxph_pairwise.html).

## Examples

``` r
adtte <- subset(tern::tern_ex_adtte, PARAMCD == "OS")
adtte$is_event <- adtte$CNSR == 0

basic_table() |>
  split_cols_by("ARMCD") |>
  analyze(
    "AVAL",
    afun = a_coxph_pairwise_j,
    extra_args = list(
      ref_path = c("ARMCD", "ARM A"),
      is_event = "is_event",
      .stats = c("pvalue", "hr", "hr_ci")
    )
  ) |>
  build_table(adtte)
#>                      ARM A      ARM B          ARM C    
#> ————————————————————————————————————————————————————————
#> p-value (log-rank)              0.0905         0.0086   
#> Hazard Ratio                     1.41           1.81    
#> 95% CI                       (0.95, 2.09)   (1.16, 2.84)
```
