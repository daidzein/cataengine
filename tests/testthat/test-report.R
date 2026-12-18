test_that("write_excel_report creates a valid multi-sheet workbook including paths with spaces and non-ASCII", {
  study <- make_synthetic_study()
  res <- run_analysis(study, list(
    analyses = c("contingency", "cochran_q", "pairwise", "chisq", "ca", "pca", "ideal"),
    ideal_product_name = "Ideal"
  ))

  dir_special <- file.path(tempdir(), "cata test café 日本語")
  dir.create(dir_special, recursive = TRUE, showWarnings = FALSE)
  out_xlsx <- file.path(dir_special, "report.xlsx")
  on.exit(unlink(dir_special, recursive = TRUE), add = TRUE)

  write_excel_report(res, out_xlsx)
  expect_true(file.exists(out_xlsx))

  sheets <- openxlsx::getSheetNames(out_xlsx)
  expect_true(all(c("Overview", "Contingency", "Cochran_Q", "Pairwise", "CA", "PCA", "Ideal_Difference") %in% sheets))
})
