test_that("a_coxph_pairwise_j forwards analysis and formatting options correctly to tern", {
  adtte <- subset(tern::tern_ex_adtte, PARAMCD == "OS")
  adtte$is_event <- adtte$CNSR == 0

  extra_args <- list(
    is_event = "is_event",
    strata = "SEX",
    control = tern::control_coxph(pval_method = "wald", conf_level = 0.9),
    .stats = c("hr", "hr_ci", "pvalue"),
    .stat_names = list(hr = "hazard", hr_ci = c("lower", "upper"), pvalue = "probability"),
    .labels = c(hr = "Custom HR"),
    .formats = c(hr = "xx.xxx")
  )

  # Here we use ref_path to specify the reference group.
  actual <- basic_table() |>
    split_cols_by("ARMCD") |>
    analyze(
      "AVAL",
      afun = a_coxph_pairwise_j,
      show_labels = "hidden",
      extra_args = c(extra_args, list(ref_path = c("ARMCD", "ARM A")))
    ) |>
    build_table(df = adtte)

  # Since this is a simple reference group without hierarchical column structure,
  # we can directly use ref_group in split_cols_by and use the tern function instead.
  expected <- basic_table() |>
    split_cols_by("ARMCD", ref_group = "ARM A") |>
    analyze(
      "AVAL",
      afun = tern::a_coxph_pairwise,
      show_labels = "hidden",
      extra_args = extra_args
    ) |>
    build_table(df = adtte)

  expect_equal(cell_values(actual), cell_values(expected))
  expect_identical(as_result_df(actual), as_result_df(expected))
  expect_identical(capture.output(print(actual)), capture.output(print(expected)))
})

test_that("a_coxph_pairwise_j compares across stacked columns within row groups", {
  adtte <- subset(tern::tern_ex_adtte, PARAMCD == "OS")
  adtte$is_event <- adtte$CNSR == 0
  adtte <- create_colspan_var(
    adtte,
    non_active_grp = "ARM A",
    non_active_grp_span_lbl = "Reference",
    active_grp_span_lbl = "Active",
    colspan_var = "span",
    trt_var = "ARMCD"
  )
  span_map <- create_colspan_map(
    adtte,
    non_active_grp = "ARM A",
    non_active_grp_span_lbl = "Reference",
    active_grp_span_lbl = "Active",
    colspan_var = "span",
    trt_var = "ARMCD"
  )
  control <- tern::control_coxph(pval_method = "wald")
  tbl <- basic_table() |>
    split_cols_by("span", split_fun = trim_levels_to_map(span_map)) |>
    split_cols_by("ARMCD") |>
    split_rows_by("SEX") |>
    analyze(
      "AVAL",
      afun = a_coxph_pairwise_j,
      show_labels = "hidden",
      extra_args = list(
        ref_path = c("span", "Reference", "ARMCD", "ARM A"),
        is_event = "is_event",
        control = control,
        .stats = c("hr", "hr_ci", "pvalue")
      )
    ) |>
    build_table(df = adtte)

  # Check that the values in the table match the expected results from tern::s_coxph_pairwise.
  values <- cell_values(tbl)
  stat_labels <- c(hr = "Hazard Ratio", hr_ci = "95% CI", pvalue = "p-value (wald)")
  for (sex in c("F", "M")) {
    for (arm in c("ARM B", "ARM C")) {
      expected <- tern::s_coxph_pairwise(
        df = subset(adtte, SEX == sex & ARMCD == arm),
        .ref_group = subset(adtte, SEX == sex & ARMCD == "ARM A"),
        .in_ref_col = FALSE,
        .var = "AVAL",
        is_event = "is_event",
        control = control
      )
      for (stat in names(stat_labels)) {
        row <- paste(sex, "AVAL", stat_labels[[stat]], sep = ".")
        col <- paste("Active", arm, sep = ".")
        expect_equal(values[[row]][[col]], expected[[stat]])
        expect_length(values[[row]][["Reference.ARM A"]], 0)
      }
    }
  }
})
