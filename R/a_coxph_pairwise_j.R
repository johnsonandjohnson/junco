#' Pairwise Cox proportional hazards analysis with a reference path
#'
#' A formatted analysis function adapting [tern::a_coxph_pairwise()] to use
#' a global reference column specified by `ref_path`. This allows comparisons
#' across stacked column headers.
#'
#' @inheritParams tern::a_coxph_pairwise
#' @inheritParams proposal_argument_convention
#' @param ... Additional arguments passed to [tern::a_coxph_pairwise()],
#'   including `is_event`, `strata`, `control`, and formatting options.
#'
#' @return Please see [tern::a_coxph_pairwise()].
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
a_coxph_pairwise_j <- function(df, .var, .df_row = NULL, .spl_context, ref_path, ...) {
  checkmate::assert_character(ref_path)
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
