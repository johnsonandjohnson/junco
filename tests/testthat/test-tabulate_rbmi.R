suppressPackageStartupMessages({
  library(broom)
  library(rbmi)
})

# rbmi test data ----

## ancova ----

test_data_ancova_pool <- structure(
  list(
    pars = list(
      trt_4 = list(est = -0.09181, ci = c(-1.439, 1.256), se = 0.6826, pvalue = 0.8932),
      lsm_ref_4 = list(est = -1.616, ci = c(-2.576, -0.6559), se = 0.4862, pvalue = 0.001094),
      lsm_alt_4 = list(est = -1.708, ci = c(-2.645, -0.7699), se = 0.4750, pvalue = 0.0004262),
      trt_5 = list(est = 1.301, ci = c(-0.5229, 3.125), se = 0.9233, pvalue = 0.1609),
      lsm_ref_5 = list(est = -4.136, ci = c(-5.437, -2.834), se = 0.6589, pvalue = 3.286e-09),
      lsm_alt_5 = list(est = -2.835, ci = c(-4.106, -1.563), se = 0.6438, pvalue = 1.971e-05)
    ),
    conf.level = 0.95,
    alternative = "two.sided",
    N = 20L,
    method = "rubin",
    rubin_df_method = "barnard-rubin",
    par_meta = data.frame(
      parameter = c("trt_4", "lsm_ref_4", "lsm_alt_4", "trt_5", "lsm_ref_5", "lsm_alt_5"),
      estimate_type = c("contrast", "lsm", "lsm", "contrast", "lsm", "lsm"),
      group = rep("THERAPY", 6),
      group_level_1 = c("PLACEBO", "DRUG", "PLACEBO", "PLACEBO", "DRUG", "PLACEBO"),
      group_level_2 = c("DRUG", NA, NA, "DRUG", NA, NA),
      contrast_label = rep(NA_character_, 6),
      visit = factor(rep(c("4", "5"), each = 3), levels = c("4", "5")),
      stringsAsFactors = FALSE
    )
  ),
  class = "pool"
)

test_data_ancova_3arms_pool <- structure(
  list(
    pars = list(
      trt_4 = list(est = 0.09102, ci = c(-1.242, 1.424), se = 0.6777, pvalue = 0.8932),
      trt_alt2_4 = list(est = 0.04445, ci = c(-1.098, 1.186), se = 0.5806, pvalue = 0.9390),
      lsm_ref_4 = list(est = -1.707, ci = c(-2.637, -0.7777), se = 0.4726, pvalue = 0.0003490),
      lsm_alt_4 = list(est = -1.616, ci = c(-2.568, -0.6647), se = 0.4837, pvalue = 0.0009277),
      lsm_alt2_4 = list(est = -1.663, ci = c(-2.326, -0.9993), se = 0.3373, pvalue = 1.294e-06),
      trt_5 = list(est = -1.330, ci = c(-3.154, 0.4941), se = 0.9270, pvalue = 0.1524),
      trt_alt2_5 = list(est = -0.6508, ci = c(-2.213, 0.9111), se = 0.7937, pvalue = 0.4129),
      lsm_ref_5 = list(est = -2.822, ci = c(-4.096, -1.547), se = 0.6477, pvalue = 1.817e-05),
      lsm_alt_5 = list(est = -4.152, ci = c(-5.454, -2.849), se = 0.6618, pvalue = 1.218e-09),
      lsm_alt2_5 = list(est = -3.472, ci = c(-4.379, -2.565), se = 0.4609, pvalue = 5.654e-13)
    ),
    conf.level = 0.95,
    alternative = "two.sided",
    N = 20L,
    method = "rubin",
    rubin_df_method = "barnard-rubin",
    par_meta = data.frame(
      parameter = c(
        "trt_4", "trt_alt2_4", "lsm_ref_4", "lsm_alt_4", "lsm_alt2_4",
        "trt_5", "trt_alt2_5", "lsm_ref_5", "lsm_alt_5", "lsm_alt2_5"
      ),
      estimate_type = rep(c("contrast", "contrast", "lsm", "lsm", "lsm"), 2),
      group = rep("THERAPY", 10),
      group_level_1 = rep(c("DRUG", "DRUG_B", "PLACEBO", "DRUG", "DRUG_B"), 2),
      group_level_2 = rep(c("PLACEBO", "PLACEBO", NA, NA, NA), 2),
      contrast_label = rep(NA_character_, 10),
      visit = factor(rep(4:5, each = 5), levels = c("4", "5")),
      stringsAsFactors = FALSE
    )
  ),
  class = "pool"
)

test_data_ancova_pool_vardf <- structure(
  list(
    pars = list(
      var_4 = list(
        est = 1,
        ci = c(2, 3),
        se = 5,
        pvalue = 0.6,
        df = 10
      ),
      trt_B_4 = list(
        est = -0.0918064463781925,
        ci = c(-1.43949684096095, 1.25588394820457),
        se = 0.68262790574849,
        pvalue = 0.893177242657404,
        df = 10
      ),
      lsm_A_4 = list(
        est = -1.61581995766697,
        ci = c(-2.57577141468279, -0.655868500651147),
        se = 0.486231596928312,
        pvalue = 0.00109370836836806,
        df = 10
      ),
      lsm_B_4 = list(
        est = -1.70762640404516,
        ci = c(-2.64531930504159, -0.769933503048726),
        se = 0.474957263044525,
        pvalue = 0.000426214829197688,
        df = 10
      ),
      var_5 = list(
        est = 1,
        ci = c(2, 3),
        se = 5,
        pvalue = 0.6,
        df = 10
      ),
      trt_B_5 = list(
        est = 1.35132885626642,
        ci = c(-0.46983381835952, 3.17249153089236),
        se = 0.921893782421201,
        pvalue = 0.144732721791534,
        df = 10
      ),
      lsm_A_5 = list(
        est = -4.22512642519727,
        ci = c(-5.52033399517686, -2.92991885521768),
        se = 0.655676842047498,
        pvalue = 1.3935203627143e-09,
        df = 10
      ),
      lsm_B_5 = list(
        est = -2.87379756893085,
        ci = c(-4.15418494506937, -1.59341019279232),
        se = 0.647945143653854,
        pvalue = 1.77994352083364e-05,
        df = 10
      )
    ),
    conf.level = 0.95,
    alternative = "two.sided",
    N = 20L,
    method = "rubin"
  ),
  class = "pool_vardf"
)

## mmrm ----

test_data_mmrm_pool_vardf <- structure(
  list(
    pars = list(
      var_B_4 = list(
        est = 1,
        ci = c(2, 3),
        se = 5,
        pvalue = 0.6,
        df = 10
      ),
      var_C_4 = list(
        est = 12,
        ci = c(4, 6),
        se = 8,
        pvalue = 0.4,
        df = 12
      ),
      trt_B_4 = list(
        est = -0.0918064463781925,
        ci = c(-1.43949684096095, 1.25588394820457),
        se = 0.68262790574849,
        pvalue = 0.893177242657404,
        df = 10
      ),
      trt_C_4 = list(
        est = -0.08064463781925,
        ci = c(-1.949684096095, 1.588394820457),
        se = 0.262790574849,
        pvalue = 0.3177242657404,
        df = 1
      ),
      lsm_A_4 = list(
        est = -1.61581995766697,
        ci = c(-2.57577141468279, -0.655868500651147),
        se = 0.486231596928312,
        pvalue = 0.00109370836836806,
        df = 10
      ),
      lsm_B_4 = list(
        est = -1.70762640404516,
        ci = c(-2.64531930504159, -0.769933503048726),
        se = 0.474957263044525,
        pvalue = 0.000426214829197688,
        df = 10
      ),
      lsm_C_4 = list(
        est = -1.762640404516,
        ci = c(-2.531930504159, -0.9933503048726),
        se = 0.4957263044525,
        pvalue = 0.0426214829197688,
        df = 1
      )
    ),
    conf.level = 0.95,
    alternative = "two.sided",
    N = 20L,
    method = "rubin"
  ),
  class = "pool_vardf"
)

# h_tidy_pool_vardf ----

test_that("h_tidy_pool_vardf is produced correctly for ANCOVA case", {
  result <- h_tidy_pool_vardf(
    test_data_ancova_pool_vardf$pars[1:4],
    visit_name = "4",
    group_names = c("A", "B")
  )
  expected <- data.frame(
    visit = c("4", "4"),
    group = c("A", "B"),
    est = c(-1.61581995766697, -1.70762640404516),
    se_est = c(0.486231596928312, 0.474957263044525),
    lower_cl_est = c(-2.57577141468279, -2.64531930504159),
    upper_cl_est = c(-0.655868500651147, -0.769933503048726),
    est_contr = c(NA, -0.0918064463781925),
    se_contr = c(NA, 0.68262790574849),
    lower_cl_contr = c(NA, -1.43949684096095),
    upper_cl_contr = c(NA, 1.25588394820457),
    p_value = c(NA, 0.893177242657404),
    relative_reduc = c(NA, 0.056817249930957),
    mse = c(NA, 1),
    df = c(NA, 10)
  )
  expect_identical(result, expected, tolerance = 0.000001)
})

test_that("h_tidy_pool_vardf is produced correctly for MMRM case", {
  result <- h_tidy_pool_vardf(
    test_data_mmrm_pool_vardf$pars,
    visit_name = "4",
    group_names = c("A", "B", "C")
  )
  checkmate::expect_data_frame(result, nrows = 3)
  expect_equal(result$mse, c(NA, 1, 12))
  expect_equal(result$df, c(NA, 10, 12))
})

# tidy.pool_vardf ----

test_that("tidy.pool_vardf is produced correctly for ANCOVA case", {
  result <- broom::tidy(test_data_ancova_pool_vardf, visits = c("4", "5"))

  expected <- data.frame(
    visit = factor(c("4", "4", "5", "5")),
    group = factor(c("A", "B", "A", "B")),
    est = c(
      -1.61581995766697,
      -1.70762640404516,
      -4.22512642519727,
      -2.87379756893085
    ),
    se_est = c(
      0.486231596928312,
      0.474957263044525,
      0.655676842047498,
      0.647945143653854
    ),
    lower_cl_est = c(
      -2.57577141468279,
      -2.64531930504159,
      -5.52033399517686,
      -4.15418494506937
    ),
    upper_cl_est = c(
      -0.655868500651147,
      -0.769933503048726,
      -2.92991885521768,
      -1.59341019279232
    ),
    est_contr = c(NA, -0.0918064463781925, NA, 1.35132885626642),
    se_contr = c(NA, 0.68262790574849, NA, 0.921893782421201),
    lower_cl_contr = c(NA, -1.43949684096095, NA, -0.46983381835952),
    upper_cl_contr = c(NA, 1.25588394820457, NA, 3.17249153089236),
    p_value = c(NA, 0.893177242657404, NA, 0.144732721791534),
    relative_reduc = c(NA, 0.056817249930957, NA, -0.319831579052295),
    mse = c(NA, 1, NA, 1),
    df = c(NA, 10, NA, 10),
    conf_level = c(0.95, 0.95, 0.95, 0.95)
  )
  expect_identical(result, expected, tolerance = 0.000001)
})

test_that("tidy.pool_vardf is produced correctly for MMRM case", {
  result <- broom::tidy(test_data_mmrm_pool_vardf, visits = "4")

  checkmate::expect_data_frame(result, nrows = 3)
  expect_equal(result$mse, c(NA, 1, 12))
  expect_equal(result$df, c(NA, 10, 12))
})

# tidy.pool ----

test_that("tidy.pool is produced correctly for ANCOVA case", {
  result <- broom::tidy(test_data_ancova_pool)

  expected <- data.frame(
    visit = factor(c("4", "4", "5", "5")),
    group = rep("THERAPY", 4),
    group_level_1 = c("DRUG", "PLACEBO", "DRUG", "PLACEBO"),
    group_level_2 = c(NA, "DRUG", NA, "DRUG"),
    lsm_est = c(-1.616, -1.708, -4.136, -2.835),
    lsm_se = c(0.4862, 0.4750, 0.6589, 0.6438),
    lsm_ci_lwr = c(-2.576, -2.645, -5.437, -4.106),
    lsm_ci_upr = c(-0.6559, -0.7699, -2.834, -1.563),
    lsm_pval = c(1.094e-03, 4.262e-04, 3.286e-09, 1.971e-05),
    contr_est = c(NA, -0.09181, NA, 1.301),
    contr_se = c(NA, 0.6826, NA, 0.9233),
    contr_ci_lwr = c(NA, -1.439, NA, -0.5229),
    contr_ci_upr = c(NA, 1.256, NA, 3.125),
    contr_pval = c(NA, 0.8932, NA, 0.1609),
    contr_relative_reduc = c(NA, 0.0568131188119, NA, -0.3145551257253),
    conf_level = rep(0.95, 4),
    alternative = rep("two.sided", 4),
    stringsAsFactors = FALSE
  )

  expect_identical(result, expected, tolerance = 1e-6)
})

test_that("tidy.pool is produced correctly for ANCOVA case (3 ARMs)", {
  result <- broom::tidy(test_data_ancova_3arms_pool)

  expected <- data.frame(
    visit = factor(c(4, 4, 4, 5, 5, 5)),
    group = rep("THERAPY", 6),
    group_level_1 = c("DRUG", "DRUG_B", "PLACEBO", "DRUG", "DRUG_B", "PLACEBO"),
    group_level_2 = c("PLACEBO", "PLACEBO", NA, "PLACEBO", "PLACEBO", NA),
    lsm_est = c(-1.616, -1.663, -1.707, -4.152, -3.472, -2.822),
    lsm_se = c(0.4837, 0.3373, 0.4726, 0.6618, 0.4609, 0.6477),
    lsm_ci_lwr = c(-2.568, -2.326, -2.637, -5.454, -4.379, -4.096),
    lsm_ci_upr = c(-0.6647, -0.9993, -0.7777, -2.849, -2.565, -1.547),
    lsm_pval = c(9.277e-04, 1.294e-06, 3.490e-04, 1.218e-09, 5.654e-13, 1.817e-05),
    contr_est = c(0.09102, 0.04445, NA, -1.330, -0.6508, NA),
    contr_se = c(0.6777, 0.5806, NA, 0.9270, 0.7937, NA),
    contr_ci_lwr = c(-1.242, -1.098, NA, -3.154, -2.213, NA),
    contr_ci_upr = c(1.424, 1.186, NA, 0.4941, 0.9111, NA),
    contr_pval = c(0.8932, 0.9390, NA, 0.1524, 0.4129, NA),
    contr_relative_reduc = c(-0.0533216168717, -0.0260398359695, NA, 0.4712969525159, 0.2306165839830, NA),
    conf_level = rep(0.95, 6),
    alternative = rep("two.sided", 6),
    stringsAsFactors = FALSE
  )

  expect_identical(result, expected, tolerance = 1e-6)
})

# s_rbmi_lsmeans ----

test_that("s_rbmi_lsmeans works with as expected with .in_ref_col = TRUE", {
  df <- tidy(test_data_ancova_pool_vardf, visits = c("4", "5"))
  result <- s_rbmi_lsmeans(
    df = df[1, ],
    .in_ref_col = TRUE
  )
  expected <- list(
    adj_mean_se = c(-1.6158200, 0.4862316),
    adj_mean_ci = formatters::with_label(c(-2.5757714, -0.6558685), "95% CI"),
    diff_mean_se = character(0),
    diff_mean_ci = formatters::with_label(character(0), "95% CI"),
    change = formatters::with_label(character(0), "Relative Reduction (%)"),
    p_value = character(0),
    additional_title_row = NULL
  )
  expect_equal(result, expected, tolerance = 1e-3)
})

test_that("s_rbmi_lsmeans works with as expected with .in_ref_col = FALSE", {
  df <- tidy(test_data_ancova_pool_vardf, visits = c("4", "5"))
  result <- s_rbmi_lsmeans(
    df = df[2, ],
    .in_ref_col = FALSE
  )
  expected <- list(
    adj_mean_se = c(-1.7076264, 0.4749573),
    adj_mean_ci = formatters::with_label(c(-2.6453193, -0.7699335), "95% CI"),
    diff_mean_se = c(-0.09180645, 0.68262791),
    diff_mean_ci = formatters::with_label(c(-1.439497, 1.255884), "95% CI"),
    change = formatters::with_label(0.05681725, "Relative Reduction (%)"),
    p_value = 0.8931772,
    additional_title_row = NULL
  )
  expect_equal(result, expected, tolerance = 1e-3)
})

test_that("s_rbmi_lsmeans also works with show_relative = increase", {
  df <- tidy(test_data_ancova_pool_vardf, visits = c("4", "5"))
  result <- s_rbmi_lsmeans(
    df = df[2, ],
    .in_ref_col = FALSE,
    show_relative = "increase"
  )
  expected <- list(
    adj_mean_se = c(-1.7076264, 0.4749573),
    adj_mean_ci = formatters::with_label(c(-2.6453193, -0.7699335), "95% CI"),
    diff_mean_se = c(-0.09180645, 0.68262791),
    diff_mean_ci = formatters::with_label(c(-1.439497, 1.255884), "95% CI"),
    change = formatters::with_label(-0.05681725, "Relative Increase (%)"),
    p_value = 0.8931772,
    additional_title_row = NULL
  )
  expect_equal(result, expected, tolerance = 1e-3)
})

# a_rbmi_lsmeans ----

test_that("a_rbmi_lsmeans works as expected in table layout", {
  df <- tidy(test_data_ancova_pool_vardf, visits = c("4", "5"))

  lyt <- basic_table() |>
    split_cols_by("group") |>
    split_rows_by("visit", split_label = "Visit", label_pos = "topleft") |>
    analyze(
      "group",
      afun = a_rbmi_lsmeans,
      extra_args = list(
        ref_path = c("group", levels(df$group)[1]),
        .stats = c(
          "adj_mean_se",
          "adj_mean_ci",
          "diff_mean_se",
          "diff_mean_ci",
          "change",
          "p_value"
        ),
        .formats = c(
          "adj_mean_se" = jjcsformat_xx("xx.xxx (xx.xxx)"),
          "adj_mean_ci" = jjcsformat_xx("(xx.xxx, xx.xxx)"),
          "diff_mean_se" = jjcsformat_xx("xx.xxx (xx.xxx)"),
          "diff_mean_ci" = jjcsformat_xx("(xx.xxx, xx.xxx)")
        ),
        .labels = c(p_value = "p-value (RBMI)")
      )
    )
  result <- expect_silent(build_table(lyt, df))

  expect_snapshot(cran = TRUE, result)
})
