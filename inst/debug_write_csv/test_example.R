
devtools::load_all()
library(rtables)

lyt <- basic_table() |>
  split_cols_by("ARM") |>
  analyze("AGE", mean)
tt <- build_table(lyt, formatters::ex_adsl)

outdir <- "inst/debug_write_csv/output/"
file  <- file.path(outdir, "tsftest01")
file2 <- file.path(outdir, "tsftest02")

# Step 1: write RTF — CSV is fully decoupled, any CSV issue cannot affect this
invisible(tt_to_tlgrtf(tt, file = file, orientation = "landscape"))

# Step 2: write CSV independently using the standalone function
df <- tt_to_tbldf(tt)
export_tlg_csv(df, file = file, output_csv_directory = outdir)

# Step 3: alternatively, export_csv = TRUE still works via tt_to_tlgrtf directly
invisible(tt_to_tlgrtf(tt, file = file2, orientation = "landscape",
  export_csv = TRUE, output_csv_directory = outdir))

# Verify files were created
stopifnot(file.exists(paste0(file,  ".rtf")))
stopifnot(file.exists(paste0(file,  ".csv")))
stopifnot(file.exists(paste0(file2, ".rtf")))
stopifnot(file.exists(paste0(file2, ".csv")))
cat("OK: all files created\n")
