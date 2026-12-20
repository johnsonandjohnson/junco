# Pool analysis results obtained from the imputed datasets

**\[experimental\]**

This function has been forked from
[`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html)
and extends its functionality to support pooling of additional variance
and degrees-of-freedom components.

This function can only be used if the analysis was performed using
[`rbmi_ancova()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_ancova.md)
or
[`rbmi_mmrm()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_mmrm.md).
Otherwise, use
[`rbmi::pool()`](https://openpharma.github.io/rbmi/latest-tag/reference/pool.html).

## Usage

``` r
rbmi_pool(
  results,
  conf.level = 0.95,
  alternative = c("two.sided", "less", "greater"),
  type = c("percentile", "normal")
)
```

## Arguments

- results:

  an analysis object created by
  [`rbmi::analyse()`](https://openpharma.github.io/rbmi/latest-tag/reference/analyse.html)
  with analysis function
  [`rbmi_ancova()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_ancova.md)
  or
  [`rbmi_mmrm()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_mmrm.md).

- conf.level:

  confidence level of the returned confidence interval. Must be a single
  number between 0 and 1. Default is 0.95.

- alternative:

  a character string specifying the alternative hypothesis, must be one
  of `"two.sided"` (default), `"greater"` or `"less"`.

- type:

  a character string of either `"percentile"` (default) or `"normal"`.
  Determines what method should be used to calculate the bootstrap
  confidence intervals. See details. Only used if
  `method_condmean(type = "bootstrap")` was specified in the original
  call to draws().

## Value

An object of class `pool_vardf`.

## See also

[`rbmi_ancova()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_ancova.md),
[`rbmi_mmrm()`](https://johnsonandjohnson.github.io/junco/reference/rbmi_mmrm.md)
