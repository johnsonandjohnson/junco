# Assert Valid Structure of a Data Frame Converted from `rbmi::pool()`

**\[stable\]**

Checks required columns, data types, key uniqueness, and reference group
matching for data frames converted from
[`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html).

## Usage

``` r
assert_rbmi_pool_df(df)
```

## Arguments

- df:

  (`data.frame`)  
  Data frame created via
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) on an
  [`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html)
  object.

## Value

Invisibly returns `TRUE` if all checks pass; otherwise throws an
informative error.
