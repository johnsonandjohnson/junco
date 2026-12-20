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

- `tidy.pool()` returns a `data.frame` with one row per visit and
  treatment group level, containing:

  - Grouping columns: `visit`, `group`, `group_level_1`, `group_level_2`

  - LS mean statistics: `est_lsm`, `se_lsm`, `lci_lsm`, `uci_lsm`,
    `pval_lsm`

  - Contrast statistics: `est_contr`, `se_contr`, `lci_contr`,
    `uci_contr`, `pval_contr`

  - Derived statistics: `relative_reduc` (ratio of contrast estimate to
    reference LS mean estimate)

  - Optional metadata columns (if requested via `metadata`):
    `conf_level`, `alternative`, `pooling_method`, `rubin_df_method`,
    `N_imputed`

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
