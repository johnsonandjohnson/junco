# Assert a Response Contingency Table

**\[stable\]**

Checks that a response table contains finite, non-negative integer-like
counts in a 2 by 2 table, optionally with a third dimension for strata.

## Usage

``` r
assert_response_table(tbl, stratified = FALSE)
```

## Arguments

- tbl:

  (`array`)  
  A 2 by 2 response table, or a 2 by 2 by strata array, containing
  finite, non-negative integer-like counts without missing values.

- stratified:

  (`flag`)  
  Whether `tbl` must have a third dimension for strata.

## Value

Invisibly returns `NULL`.
