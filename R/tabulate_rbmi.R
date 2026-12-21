#' Tabulation of RBMI Results
#'
#' @description `r lifecycle::badge('experimental')`
#'
#' Functions that produce tables from RBMI data.
#'
#' @name tabulate_rbmi
#'
#' @param x (`pool` or `pool_vardf`)\cr An object returned by [rbmi::pool()]
#'   (for `tidy.pool()`) or [rbmi_pool()] (for `tidy.pool_vardf()`).
#'
NULL

#' @describeIn tabulate_rbmi
#' Specific method for [generics::tidy()] (re-exported by [broom::tidy()]) to
#' extract and reshape pooled results from [rbmi::pool()] into a wide
#' `data.frame`.
#' Combines least-squares (LS) means, treatment contrasts, relative reduction
#' estimates, and optional pooling metadata across visits.
#'
#' @method tidy pool
#'
#' @param metadata (`character` or `NULL`)\cr Metadata fields to append as
#'   columns. If not `NULL`, must be a unique subset of \{`"conf_level"`,
#'   `"alternative"`, `"pooling_method"`, `"rubin_df_method"`, `"N_imputed"`\}.
#' @param ... Additional arguments required by the `tidy()` generic but
#'   currently ignored.
#'
#' @return
#' * `tidy.pool()` returns a `data.frame` with one row per visit and treatment
#'   group level, containing:
#'   * Grouping columns: `visit`, `group`, `group_level_1`, `group_level_2`
#'   * LS mean statistics: `est_lsm`, `se_lsm`, `lci_lsm`, `uci_lsm`, `pval_lsm`
#'   * Contrast statistics: `est_contr`, `se_contr`, `lci_contr`, `uci_contr`,
#'     `pval_contr`
#'   * Derived statistics: `relative_reduc` (ratio of contrast estimate to
#'     reference LS mean estimate)
#'   * Optional metadata columns (if requested via `metadata`): `conf_level`,
#'     `alternative`, `pooling_method`, `rubin_df_method`, `N_imputed`
#'
#' @importFrom generics tidy
#' @export
tidy.pool <- function(x, metadata = c("conf_level", "alternative"), ...) {
  checkmate::assert_class(x, "pool")
  checkmate::assert_character(metadata, unique = TRUE, null.ok = TRUE)
  checkmate::assert_subset(
    metadata,
    choices = c("conf_level", "alternative", "pooling_method", "rubin_df_method", "N_imputed")
  )

  df <- as.data.frame(x)
  assert_rbmi_pool_df(df)

  # 1. Split the dataset into lsm and contrast subsets.
  lsm_cols <- c("visit", "group", "group_level_1", "est", "se", "lci", "uci", "pval")
  is_lsm <- df$estimate_type == "lsm"
  is_contr <- df$estimate_type == "contrast"

  lsm_df <- df[is_lsm, lsm_cols, drop = FALSE]
  contrast_df <- df[is_contr, c(lsm_cols, "group_level_2"), drop = FALSE]

  # 2. Join lsm and contrast.
  lsm_contrast_df <- merge(
    x = lsm_df,
    y = contrast_df,
    by = c("visit", "group", "group_level_1"),
    suffixes = c("_lsm", "_contr"),
    all = TRUE
  )

  # 3. Add relative_reduc stat.
  ref_est <- unique(lsm_df[, c("visit", "group", "group_level_1", "est")])
  colnames(ref_est)[3L] <- "group_level_2"
  colnames(ref_est)[4L] <- "ref_est"

  result <- merge(
    lsm_contrast_df,
    ref_est,
    by = c("visit", "group", "group_level_2"),
    all.x = TRUE
  )

  result$relative_reduc <- result$est_contr / result$ref_est
  result$ref_est <- NULL

  # Order columns.
  group_cols <- sort(grep("^group", names(result), value = TRUE))
  other_cols <- setdiff(names(result), c("visit", group_cols))
  result <- result[, c("visit", group_cols, other_cols), drop = FALSE]

  # 4. Add metadata.
  if ("conf_level" %in% metadata) {
    result$conf_level <- x$conf.level
  }
  if ("alternative" %in% metadata) {
    result$alternative <- x$alternative
  }
  if ("pooling_method" %in% metadata) {
    result$pooling_method <- x$method
  }
  if ("rubin_df_method" %in% metadata) {
    result$rubin_df_method <- x$rubin_df_method
  }
  if ("N_imputed" %in% metadata) {
    result$N_imputed <- x$N
  }

  # Temporary just to match s_rbmi_lsmeans(), which we plan to remove
  # in favor of s_lsmeans().
  result$group <- NULL
  names(result)[names(result) == "group_level_1"] <- "group"
  names(result)[names(result) == "est_lsm"] <- "est"
  names(result)[names(result) == "se_lsm"] <- "se_est"
  names(result)[names(result) == "lci_lsm"] <- "lower_cl_est"
  names(result)[names(result) == "uci_lsm"] <- "upper_cl_est"
  names(result)[names(result) == "lci_contr"] <- "lower_cl_contr"
  names(result)[names(result) == "uci_contr"] <- "upper_cl_contr"
  names(result)[names(result) == "pval_contr"] <- "p_value"

  result
}

#' @describeIn tabulate_rbmi
#' Specific method for [generics::tidy()] (re-exported by [broom::tidy()]) to
#' extract and reshape pooled results from [rbmi_pool()] into a wide
#' `data.frame`.
#' Combines least-squares (LS) means, treatment contrasts, relative reduction
#' estimates, and optional variance elements and degrees-of-freedom components
#' across visits.
#'
#' @param visits (`character`)\cr All visit levels. These cannot be reliably
#'   inferred from `x`.
#'
#' @return
#' * `tidy.pool_vardf()` returns a `data.frame` containing the pooled analysis
#'   results from [rbmi_pool()].
#'
#' @importFrom generics tidy
#' @export
tidy.pool_vardf <- function(x, visits, ...) {
  checkmate::assert_class(x, "pool_vardf")
  checkmate::assert_character(visits)

  ls_raw <- x$pars

  has_lsm <- grepl("^lsm_", names(ls_raw))
  has_first_visit <- grepl(paste0("_", visits[1]), names(ls_raw), fixed = TRUE)
  is_lsm_first_visit <- has_lsm & has_first_visit

  group_names <- names(ls_raw)[is_lsm_first_visit]
  group_names <- gsub(pattern = "^lsm_", replacement = "", x = group_names)
  group_names <- gsub(pattern = paste0("_", visits[1]), replacement = "", x = group_names, fixed = TRUE)

  spl <- rep(visits, each = length(ls_raw) / length(visits))

  ls_split <- split(ls_raw, spl)

  ls_df <- mapply(
    FUN = h_tidy_pool_vardf,
    x = ls_split,
    visit_name = visits,
    MoreArgs = list(group_names = group_names),
    SIMPLIFY = FALSE
  )

  result <- do.call(rbind, unname(ls_df))

  result$visit <- factor(result$visit, levels = visits)
  result$group <- factor(result$group, levels = group_names)
  result$conf_level <- x$conf.level

  result
}

#' @noRd
#'
#' @describeIn tabulate_rbmi
#' Helper function for tidy.pool_vardf() that handles a single visit.
#'
#' @param x (`list`)\cr is a list of pooled object from [rbmi_pool()] analysis
#'   results. This list includes analysis results, confidence level, hypothesis
#'   testing type.
#' @param visit_name (`string`)\cr single visit level.
#' @param group_names (`character`)\cr group levels.
#'
#' @keywords internal
h_tidy_pool_vardf <- function(x, visit_name, group_names) {
  checkmate::assert_list(x)
  checkmate::assert_string(visit_name)
  checkmate::assert_character(group_names)

  ref_name <- paste0("lsm_", group_names[1], "_", visit_name)
  ref <- x[[ref_name]]

  list2df <- \(l) with(l, data.frame(est, ci_l = ci[1], ci_u = ci[2], se, pvalue, df))

  var_name <- paste0("var_", visit_name)
  var <- if (var_name %in% names(x)) {
    # This is the case for ANCOVA.
    list2df(x[[var_name]])
  } else {
    # This is the case for MMRM.
    var_names <- paste0("var_", group_names[-1], "_", visit_name)
    checkmate::assert_subset(var_names, names(x))
    var_dfs <- lapply(x[var_names], list2df)
    var <- do.call(rbind, var_dfs)
  }

  contr_names <- paste0("trt_", group_names[-1], "_", visit_name)
  contr_dfs <- lapply(x[contr_names], list2df)
  contr <- do.call(rbind, contr_dfs)

  alt_names <- paste0("lsm_", group_names[-1], "_", visit_name)
  alt_dfs <- lapply(x[alt_names], list2df)
  alt <- do.call(rbind, alt_dfs)

  df_ref <- data.frame(
    visit = visit_name,
    group = group_names[1],
    est = ref$est,
    se_est = ref$se,
    lower_cl_est = ref$ci[1],
    upper_cl_est = ref$ci[2],
    est_contr = NA_real_,
    se_contr = NA_real_,
    lower_cl_contr = NA_real_,
    upper_cl_contr = NA_real_,
    p_value = NA_real_,
    relative_reduc = NA_real_,
    mse = NA_real_,
    df = NA_real_,
    stringsAsFactors = FALSE
  )
  df_alt <- data.frame(
    visit = visit_name,
    group = group_names[-1],
    est = alt$est,
    se_est = alt$se,
    lower_cl_est = alt$ci_l,
    upper_cl_est = alt$ci_u,
    est_contr = contr$est,
    se_contr = contr$se,
    lower_cl_contr = contr$ci_l,
    upper_cl_contr = contr$ci_u,
    p_value = contr$pvalue,
    relative_reduc = contr$est / df_ref$est,
    mse = var$est,
    df = var$df,
    stringsAsFactors = FALSE
  )
  rbind(df_ref, df_alt)
}

#' @describeIn tabulate_rbmi Statistics function which is extracting estimates
#'   from a tidied RBMI results data frame.
#'
#' @param df (`data.frame`)\cr input with LS means results.
#' @param .in_ref_col (`flag`)\cr whether reference column is specified.
#' @param show_relative (`string`)\cr 'reduction' if (`control - treatment`, default)
#'   or 'increase' (`treatment - control`) of relative change from baseline?
#' @return
#' * `s_rbmi_lsmeans()` returns a list of statistics extracted from a tidied LS means data frame.
#' @export
s_rbmi_lsmeans <- function(df, .in_ref_col, show_relative = c("reduction", "increase")) {
  checkmate::assert_flag(.in_ref_col)

  show_relative <- match.arg(show_relative)
  if_not_ref <- function(x) if (.in_ref_col) character() else x
  list(
    adj_mean_se = c(df$est, df$se_est),
    adj_mean_ci = with_label(c(df$lower_cl_est, df$upper_cl_est), f_conf_level(df$conf_level)),
    diff_mean_se = if_not_ref(c(df$est_contr, df$se_contr)),
    diff_mean_ci = with_label(
      if_not_ref(c(df$lower_cl_contr, df$upper_cl_contr)),
      f_conf_level(df$conf_level)
    ),
    change = switch(show_relative,
      reduction = with_label(if_not_ref(df$relative_reduc), "Relative Reduction (%)"),
      increase = with_label(if_not_ref(-df$relative_reduc), "Relative Increase (%)")
    ),
    p_value = if_not_ref(df$p_value),
    additional_title_row = NULL
  )
}

#' @describeIn tabulate_rbmi Formatted Analysis function which is used as `afun`.
#'
#' @inheritParams proposal_argument_convention
#' @export
a_rbmi_lsmeans <- function(
  df,
  ref_path,
  .spl_context,
  ...,
  .stats = NULL,
  .formats = NULL,
  .labels = NULL,
  .indent_mods = NULL
) {
  # Check for additional parameters to the statistics function
  dots_extra_args <- list(...)

  # Only support default stats, not custom stats
  .stats <- .split_std_from_custom_stats(.stats)$default_stats

  # Obtain reference column information
  ref <- get_ref_info(ref_path, .spl_context)

  # Apply statistics function
  x_stats <- .apply_stat_functions(
    default_stat_fnc = s_rbmi_lsmeans,
    custom_stat_fnc_list = NULL,
    args_list = c(df = list(df), .in_ref_col = ref$in_ref_col, dots_extra_args)
  )

  # Format according to specifications
  format_stats(
    x_stats,
    method_groups = "tabulate_rbmi",
    stats_in = .stats,
    formats_in = .formats,
    labels_in = .labels,
    indents_in = .indent_mods
  )
}
