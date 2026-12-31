#' Tabulation of Least Square Means Results
#'
#' @description `r lifecycle::badge('stable')`
#'
#' These functions can be used to produce tables from LS means, e.g. from
#' [fit_mmrm_j()] or [fit_ancova()].
#'
#' @note These functions have been forked from the `tern.mmrm` package.
#'   Additional features are:
#'
#'   * Additional `ref_path` argument for `tern.mmrm::summarize_lsmeans()`.
#'   * The function is more general in that it also works for LS means results
#'     from ANCOVA
#'   * Additional statistic `diff_mean_est_ci` is returned
#'   * P-value sidedness can be chosen
#'
#' @name tabulate_lsmeans
#' @return
#' * For `s_lsmeans()`, a list containing the same statistics returned by
#'   `tern.mmrm::s_mmrm_lsmeans()`, with the additional `diff_mean_est_ci`
#'   three-elements statistic.
#' * For `a_lsmeans()`, a `VertalRowsSection` as returned by [rtables::in_rows()].
#'
#' @examples
#' fit <- fit_mmrm_j(
#'   vars = list(
#'     response = "FEV1",
#'     covariates = c("RACE", "SEX"),
#'     id = "USUBJID",
#'     arm = "ARMCD",
#'     visit = "AVISIT"
#'   ),
#'   data = mmrm::fev_data,
#'   cor_struct = "unstructured",
#'   weights_emmeans = "equal"
#' )
NULL

#' @describeIn tabulate_lsmeans Helper method (for [broom::tidy()]) to prepare
#'   a `data.frame` from an `tern_model` object containing the least-squares
#'   means and contrasts.
#' @method tidy tern_model
#' @importFrom generics tidy
#' @export
#' @examples
#'
#' df <- broom::tidy(fit)
#' df
#'
tidy.tern_model <- function(x, ...) {
  vars <- x$vars
  by_cols <- c(vars$subgroup, vars$visit, vars$arm)

  estimates <- x$lsmeans$estimates
  est_non_by_cols <- !names(estimates) %in% by_cols
  names(estimates)[est_non_by_cols] <- paste0("lsm_", names(estimates)[est_non_by_cols])

  df <- if (is.null(vars$arm)) {
    estimates
  } else {
    contrasts <- x$lsmeans$contrasts
    contr_non_by_cols <- !names(contrasts) %in% by_cols
    names(contrasts)[contr_non_by_cols] <- paste0("contr_", names(contrasts)[contr_non_by_cols])

    merge(x = estimates, y = contrasts, by = by_cols, all = TRUE)
  }

  stat_cols <- !names(df) %in% unlist(vars, use.names = FALSE)
  names(df)[stat_cols] <- sub("estimate", "est", names(df)[stat_cols])
  names(df)[stat_cols] <- sub("lower_cl", "ci_lwr", names(df)[stat_cols])
  names(df)[stat_cols] <- sub("upper_cl", "ci_upr", names(df)[stat_cols])
  names(df)[stat_cols] <- sub("p_value", "pval", names(df)[stat_cols])

  if (!is.null(vars$arm)) {
    df[[vars$arm]] <- factor(df[[vars$arm]], levels = levels(estimates[[vars$arm]]))
  }
  df[[vars$visit]] <- factor(df[[vars$visit]], levels = levels(estimates[[vars$visit]]))
  if (!is.null(vars$subgroup)) {
    df[[vars$subgroup]] <- factor(df[[vars$subgroup]], levels = levels(estimates[[vars$subgroup]]))
  }
  df$conf_level <- x$conf_level
  if (!is.null(x$mse)) {
    df$mse <- x$mse[df[[vars$visit]]]
  }
  if (!is.null(x$df)) {
    df$df <- x$df[df[[vars$visit]]]
  }

  df
}

#' @describeIn tabulate_lsmeans Statistics function which extracts estimates
#'   from a tidied least-squares means data frame.
#' @inheritParams proposal_argument_convention
#' @export
#' @examples
#' s_lsmeans(df[8, ], .in_ref_col = FALSE)
#' s_lsmeans(
#'   df[8, ],
#'   .in_ref_col = FALSE, alternative = "greater", show_relative = "increase"
#' )
#'
s_lsmeans <- function(df,
                      .in_ref_col,
                      alternative = c("two.sided", "less", "greater"),
                      show_relative = c("reduction", "increase")) {
  alternative <- match.arg(alternative)
  show_relative <- match.arg(show_relative)
  if_not_ref <- function(x) if (.in_ref_col) character() else x
  list(
    n = df$lsm_n,
    adj_mean_se = c(df$lsm_est, df$lsm_se),
    adj_mean_ci = with_label(
      c(df$lsm_ci_lwr, df$lsm_ci_upr),
      paste0("Adjusted Mean ", f_conf_level(df$conf_level))
    ),
    adj_mean_est_ci = with_label(
      c(df$lsm_est, df$lsm_ci_lwr, df$lsm_ci_upr),
      paste0("Adjusted Mean (", f_conf_level(df$conf_level), ")")
    ),
    diff_mean_se = if_not_ref(c(df$contr_est, df$contr_se)),
    diff_mean_ci = with_label(
      if_not_ref(c(df$contr_ci_lwr, df$contr_ci_upr)),
      paste0("Difference in Adjusted Means ", f_conf_level(df$conf_level))
    ),
    diff_mean_est_ci = with_label(
      if_not_ref(c(df$contr_est, df$contr_ci_lwr, df$contr_ci_upr)),
      paste0("Difference in Adjusted Means (", f_conf_level(df$conf_level), ")")
    ),
    change = switch(show_relative,
      reduction = with_label(if_not_ref(df$contr_relative_reduc), "Relative Reduction (%)"),
      increase = with_label(if_not_ref(-df$contr_relative_reduc), "Relative Increase (%)")
    ),
    p_value = if_not_ref(switch(alternative,
      two.sided = with_label(df$contr_pval, "2-sided p-value"),
      less = with_label(df$contr_pval_less, "1-sided p-value (less)"),
      greater = with_label(df$contr_pval_greater, "1-sided p-value (greater)")
    ))
  )
}

#' @describeIn tabulate_lsmeans Formatted Analysis function to be used as `afun`
#' @export
#' @examples
#' dat_adsl <- mmrm::fev_data |>
#'   dplyr::select(USUBJID, ARMCD) |>
#'   unique()
#'
#' basic_table() |>
#'   split_cols_by("ARMCD") |>
#'   add_colcounts() |>
#'   split_rows_by("AVISIT") |>
#'   analyze(
#'     "AVISIT",
#'     afun = a_lsmeans,
#'     show_labels = "hidden",
#'     na_str = tern::default_na_str(),
#'     extra_args = list(
#'       .stats = c(
#'         "n",
#'         "adj_mean_se",
#'         "adj_mean_ci",
#'         "diff_mean_se",
#'         "diff_mean_ci"
#'       ),
#'       .labels = c(
#'         adj_mean_se = "Adj. LS Mean (Std. Error)",
#'         adj_mean_ci = "95% CI",
#'         diff_mean_ci = "95% CI"
#'       ),
#'       .formats = c(adj_mean_se = jjcsformat_xx("xx.x (xx.xx)")),
#'       alternative = "greater",
#'       ref_path = c("ARMCD", fit$ref_level)
#'     )
#'   ) |>
#'   build_table(
#'     df = broom::tidy(fit),
#'     alt_counts_df = dat_adsl
#'   )
#'
a_lsmeans <- function(df,
                      ref_path,
                      .spl_context,
                      ...,
                      .stats = NULL,
                      .formats = NULL,
                      .labels = NULL,
                      .indent_mods = NULL) {
  # Check for additional parameters to the statistics function
  dots_extra_args <- list(...)

  # Only support default stats, not custom stats
  .stats <- .split_std_from_custom_stats(.stats)$default_stats

  # Obtain reference column information
  ref <- get_ref_info(ref_path, .spl_context)

  # Apply statistics function
  x_stats <- .apply_stat_functions(
    default_stat_fnc = s_lsmeans,
    custom_stat_fnc_list = NULL,
    args_list = c(df = list(df), .in_ref_col = ref$in_ref_col, dots_extra_args)
  )

  # Format according to specifications
  format_stats(
    x_stats,
    method_groups = "tabulate_lsmeans",
    stats_in = .stats,
    formats_in = .formats,
    labels_in = .labels,
    indents_in = .indent_mods
  )
}
