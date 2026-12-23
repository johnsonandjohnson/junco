#' Pairwise Cox proportional hazards analysis with a reference path
#'
#' A formatted analysis function adapting [tern::a_coxph_pairwise()] to use
#' a global reference column specified by `ref_path`. This allows comparisons
#' across stacked column headers.
#'
#' @param df (`data.frame`)\cr Input data.
#' @param .var (`string`)\cr Name of the time-to-event variable.
#' @param .df_row (`data.frame` or `NULL`)\cr Current row data, used by tern
#'   for automatic formatting.
#' @param ref_path (`character`)\cr Path to the reference group; see [get_ref_info()].
#' @param .spl_context (`data.frame`)\cr Split context supplied by `rtables`.
#' @param ... Additional arguments passed to [tern::a_coxph_pairwise()],
#'   including `is_event`, `strata`, `control`, and formatting options.
#'
#' @return A formatted [rtables::in_rows()] result.
#' @export
#'
#' @examples
#' adtte <- subset(tern::tern_ex_adtte, PARAMCD == "OS")
#' adtte$is_event <- adtte$CNSR == 0
#'
#' basic_table() |>
#'   split_cols_by("ARMCD") |>
#'   analyze(
#'     "AVAL",
#'     afun = a_coxph_pairwise_j,
#'     extra_args = list(
#'       ref_path = c("ARMCD", "ARM A"),
#'       is_event = "is_event",
#'       .stats = c("pvalue", "hr", "hr_ci")
#'     )
#'   ) |>
#'   build_table(adtte)
a_coxph_pairwise_j <- function(df, .var, .df_row = NULL, ref_path, .spl_context, ...) {
  ref <- get_ref_info(ref_path, .spl_context)
  tern::a_coxph_pairwise(
    df,
    ...,
    .ref_group = ref$ref_group,
    .in_ref_col = ref$in_ref_col,
    .var = .var,
    .df_row = .df_row
  )
}
