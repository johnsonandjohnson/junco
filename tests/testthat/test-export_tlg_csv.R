## Tests for export_tlg_csv() and its integration with tt_to_tlgrtf()

outdir <- file.path(rprojroot::find_package_root_file(), "inst", "debug_write_csv", "output")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

mk_tbl <- function() {
  lyt <- rtables::basic_table() |>
    rtables::split_rows_by("Species") |>
    rtables::analyze("Sepal.Length", mean)
  rtables::build_table(lyt, iris)
}

mk_df <- function() {
  tt_to_tbldf(mk_tbl())
}

# --- export_tlg_csv() standalone ---

testthat::test_that("export_tlg_csv writes csv next to rtf when output_csv_directory is NULL", {
  df   <- mk_df()
  file <- file.path(outdir, "csv_test_01")
  suppressMessages(export_tlg_csv(df, file = file))
  testthat::expect_true(file.exists(paste0(file, ".csv")))
})

testthat::test_that("export_tlg_csv writes csv to explicit directory", {
  df   <- mk_df()
  file <- file.path(outdir, "csv_test_02")
  suppressMessages(export_tlg_csv(df, file = file, output_csv_directory = outdir))
  testthat::expect_true(file.exists(file.path(outdir, "csv_test_02.csv")))
})

testthat::test_that("export_tlg_csv emits success message only after successful write", {
  df   <- mk_df()
  file <- file.path(outdir, "csv_test_03")
  testthat::expect_message(
    export_tlg_csv(df, file = file),
    regexp = "Saving csv as"
  )
})

testthat::test_that("export_tlg_csv falls back to rtf dir and messages when output_csv_directory does not exist", {
  df      <- mk_df()
  file    <- file.path(outdir, "csv_test_04")
  bad_dir <- file.path(outdir, "no_such_dir")
  testthat::expect_message(
    export_tlg_csv(df, file = file, output_csv_directory = bad_dir),
    regexp = "does not exist; csv saved as"
  )
  testthat::expect_true(file.exists(paste0(file, ".csv")))
})

testthat::test_that("export_tlg_csv returns path invisibly on success", {
  df     <- mk_df()
  file   <- file.path(outdir, "csv_test_05")
  result <- suppressMessages(export_tlg_csv(df, file = file))
  testthat::expect_equal(result, paste0(file, ".csv"))
})

testthat::test_that("export_tlg_csv emits message and returns NULL invisibly on write failure", {
  df       <- mk_df()
  bad_file <- file.path(tempdir(), "no_such_dir", "csv_test_06")
  testthat::expect_message(
    result <- export_tlg_csv(df, file = bad_file),
    regexp = "CSV export failed"
  )
  testthat::expect_null(result)
})

testthat::test_that("export_tlg_csv write failure does not propagate as an error or warning", {
  df       <- mk_df()
  bad_file <- file.path(tempdir(), "no_such_dir", "csv_test_07")
  testthat::expect_no_warning(
    testthat::expect_no_error(
      suppressMessages(export_tlg_csv(df, file = bad_file))
    )
  )
})

# --- tt_to_tlgrtf() delegates to export_tlg_csv() ---

testthat::test_that("tt_to_tlgrtf with export_csv = TRUE produces both RTF and CSV", {
  tt   <- mk_tbl()
  file <- file.path(tempdir(), "csvtest08")
  suppressMessages(tt_to_tlgrtf(tt, file = file, export_csv = TRUE))
  testthat::expect_true(file.exists(paste0(file, ".rtf")))
  testthat::expect_true(file.exists(paste0(file, ".csv")))
})

testthat::test_that("tt_to_tlgrtf RTF is written even when CSV write would fail", {
  tt      <- mk_tbl()
  file    <- file.path(tempdir(), "csvtest09")
  bad_dir <- file.path(tempdir(), "nosuchdir")

  local_mock <- function(...) stop("simulated write failure")
  testthat::with_mocked_bindings(
    suppressMessages(
      tt_to_tlgrtf(tt, file = file, export_csv = TRUE, output_csv_directory = bad_dir)
    ),
    write.csv = local_mock,
    .package  = "utils"
  )
  testthat::expect_true(file.exists(paste0(file, ".rtf")))
})

testthat::test_that("tt_to_tlgrtf with export_csv = FALSE produces no CSV", {
  tt   <- mk_tbl()
  file <- file.path(tempdir(), "csvtest10")
  invisible(tt_to_tlgrtf(tt, file = file, export_csv = FALSE))
  testthat::expect_false(file.exists(paste0(file, ".csv")))
})
