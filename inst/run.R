#!/usr/bin/env Rscript
suppressPackageStartupMessages(library(cataengine))

parse_args <- function(a) {
  out <- list(); i <- 1
  while (i <= length(a)) {
    if (startsWith(a[i], "--") && i < length(a)) {
      out[[sub("^--", "", a[i])]] <- a[i + 1]; i <- i + 2
    } else i <- i + 1
  }
  out
}

args <- parse_args(commandArgs(trailingOnly = TRUE))
if (is.null(args$input) || is.null(args$out)) {
  cat("Usage: Rscript run.R --input data.csv [--settings settings.json] --out outdir\n", file = stderr())
  quit(save = "no", status = 64)
}
out_dir <- args$out
tables_dir <- file.path(out_dir, "tables")
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
unlink(file.path(out_dir, "error.json"))

write_error <- function(code, message, check, status) {
  jsonlite::write_json(list(code = code, message = message, check = check),
                       file.path(out_dir, "error.json"), auto_unbox = TRUE, pretty = TRUE)
  quit(save = "no", status = status)
}

write_csv_utf8 <- function(df, path) {
  utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8")
}

main <- function() {
  data <- utils::read.csv(
    args$input, fileEncoding = "UTF-8-BOM", strip.white = TRUE,
    stringsAsFactors = FALSE, na.strings = c("", "NA"),
    colClasses = c(panelist = "character", product = "character", attribute = "character")
  )
  settings <- if (!is.null(args$settings)) jsonlite::fromJSON(args$settings, simplifyVector = TRUE) else list()

  res <- run_analysis(data, settings, input_file = basename(args$input))

  jsonlite::write_json(res, file.path(out_dir, "results.json"),
                       auto_unbox = TRUE, digits = NA, na = "null",
                       dataframe = "rows", pretty = TRUE)

  r <- res$results
  if (!is.null(r$contingency)) {
    m <- r$contingency$values
    colnames(m) <- as.character(r$contingency$cols)
    df <- data.frame(attribute = as.character(r$contingency$rows), m, check.names = FALSE)
    write_csv_utf8(df, file.path(tables_dir, "contingency.csv"))
  }
  if (!is.null(r$cochran_q)) {
    write_csv_utf8(r$cochran_q, file.path(tables_dir, "cochran_q.csv"))
  }
  if (!is.null(r$pairwise) && isTRUE(r$pairwise$computed)) {
    prods <- as.character(r$pairwise$products)
    pw_df <- do.call(rbind, lapply(r$pairwise$table, function(row) {
      vals <- sprintf("%.3f (%s)", as.numeric(row$proportions), as.character(row$letters))
      as.data.frame(c(list(attribute = row$attribute), stats::setNames(as.list(vals), prods)),
                    check.names = FALSE, stringsAsFactors = FALSE)
    }))
    write_csv_utf8(pw_df, file.path(tables_dir, "pairwise_letters.csv"))
    write_csv_utf8(r$pairwise$pairs, file.path(tables_dir, "pairwise_pairs.csv"))
  }
  if (!is.null(r$ca) && isTRUE(r$ca$computed)) {
    write_csv_utf8(r$ca$eigenvalues, file.path(tables_dir, "ca_eigenvalues.csv"))
    write_csv_utf8(r$ca$products, file.path(tables_dir, "ca_products.csv"))
    write_csv_utf8(r$ca$attributes, file.path(tables_dir, "ca_attributes.csv"))
  }
  if (!is.null(r$pca) && isTRUE(r$pca$computed)) {
    write_csv_utf8(r$pca$eigenvalues, file.path(tables_dir, "pca_eigenvalues.csv"))
    write_csv_utf8(r$pca$products, file.path(tables_dir, "pca_products.csv"))
    write_csv_utf8(r$pca$attributes, file.path(tables_dir, "pca_attributes.csv"))
  }
  if (!is.null(r$ideal) && isTRUE(r$ideal$computed)) {
    write_csv_utf8(r$ideal$summary, file.path(tables_dir, "ideal_summary.csv"))
    write_csv_utf8(r$ideal$differences, file.path(tables_dir, "ideal_differences.csv"))
  }

  write_excel_report(res, file.path(out_dir, "report.xlsx"))
  cat("OK: results written to", out_dir, "\n")
}

tryCatch(
  main(),
  cata_error = function(e) write_error(e$code, conditionMessage(e), e$check, 1),
  error = function(e) write_error("INTERNAL_ERROR",
    paste("Unexpected error:", conditionMessage(e)), "internal", 2)
)
