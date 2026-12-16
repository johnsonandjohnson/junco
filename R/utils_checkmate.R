#' @title Check if `.alt_df_full` is `NULL`
#'
#' @description
#' For example, in `a_patyrs_j()`, if `source` is `"alt_df"`, we need to check
#' if `.alt_df_full` is `NULL`.
#'
#' @keywords internal
check_alt_df_full <- function(argument, values, .alt_df_full) {
  if (!argument %in% values || !is.null(.alt_df_full)) {
    return(invisible())
  }

  name <- deparse(substitute(argument))

  stop(
    sprintf('`.alt_df_full` cannot be `NULL` when `%s` is `"%s"`', name, argument)
  )
}

#' @title Assert a Response Contingency Table
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Checks that a response table contains finite, non-negative integer-like
#' counts in a 2 by 2 table, optionally with a third dimension for strata.
#'
#' @param tbl (`array`)\cr A 2 by 2 response table, or a 2 by 2 by strata array,
#'   containing finite, non-negative integer-like counts without missing values.
#' @param stratified (`flag`)\cr Whether `tbl` must have a third dimension for
#'   strata.
#'
#' @return Invisibly returns `NULL`.
#' @keywords internal
assert_response_table <- function(tbl, stratified = FALSE) {
  checkmate::assert_flag(stratified)
  d <- if (stratified) 3L else 2L
  checkmate::assert_array(tbl, mode = "integerish", d = d)
  checkmate::assert_true(identical(dim(tbl)[1:2], c(2L, 2L)))
  checkmate::assert_numeric(tbl, lower = 0, finite = TRUE, any.missing = FALSE)
  invisible(NULL)
}

#' @title Assert Valid Structure of a Data Frame Converted from `rbmi::pool()`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Checks required columns, data types, key uniqueness, and reference group
#' matching for data frames converted from [rbmi::pool()].
#'
#' @param df (`data.frame`)\cr Data frame created via `as.data.frame()` on an
#'   [rbmi::pool()] object.
#'
#' @return Invisibly returns `TRUE` if all checks pass; otherwise throws an
#'   informative error.
#'
#' @keywords internal
assert_rbmi_pool_df <- function(df) {
  # Check basic data frame structure and required columns.
  required_cols <- c(
    "estimate_type", "visit", "group", "group_level_1", "group_level_2",
    "est", "se", "lci", "uci", "pval"
  )
  checkmate::assert_data_frame(df, min.rows = 2L, col.names = "strict")
  checkmate::assert_names(colnames(df), must.include = required_cols)
  checkmate::assert_data_frame(
    df[, required_cols, drop = FALSE],
    types = c("character", "factor", rep("character", 3), rep("numeric", 5))
  )

  # Check 'estimate_type'.
  checkmate::assert_set_equal(unique(df$estimate_type), c("lsm", "contrast"))

  lsm_rows <- df[df$estimate_type == "lsm", , drop = FALSE]
  contrast_rows <- df[df$estimate_type == "contrast", , drop = FALSE]

  # Check against missingness.
  checkmate::assert_factor(df$visit, empty.levels.ok = FALSE, any.missing = FALSE)
  checkmate::assert_character(df$group, any.missing = FALSE)
  checkmate::assert_true(length(unique(df$group)) == 1L)
  checkmate::assert_character(df$group_level_1, any.missing = FALSE)

  if (!all(is.na(lsm_rows$group_level_2))) {
    stop("Column `group_level_2` must contain only `NA` values in 'lsm' rows.", call. = FALSE)
  }
  if (anyNA(contrast_rows$group_level_2)) {
    stop("Column `group_level_2` cannot contain `NA` values in 'contrast' rows.", call. = FALSE)
  }

  # Ensure row uniqueness within ('visit', 'group_level_1', 'group_level_2', 'estimate_type').
  key_cols <- c("visit", "group_level_1", "group_level_2", "estimate_type")
  if (anyDuplicated(df[, key_cols, drop = FALSE]) > 0L) {
    stop(
      sprintf(
        "Duplicate records for columns ('%s') found in 'df'.",
        paste(key_cols, collapse = "', '")
      ),
      call. = FALSE
    )
  }

  # Validate matching of group_level_2 (contrast) to group_level_1 (lsm) within visit.
  lsm_visit_gr1 <- unique(lsm_rows[, c("visit", "group_level_1")])
  contrast_visit_gr2 <- unique(contrast_rows[, c("visit", "group_level_2")])

  matched <- merge(
    contrast_visit_gr2,
    lsm_visit_gr1,
    by.x = c("visit", "group_level_2"),
    by.y = c("visit", "group_level_1")
  )

  if (nrow(matched) != nrow(contrast_visit_gr2)) {
    stop(
      "Every `group_level_2` in 'contrast' rows must have a matching 'lsm' row",
      " with the same (`visit`, `group_level_1`).",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
