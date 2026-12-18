test_that("run_analysis works end to end across all v1 analyses", {
  study <- make_synthetic_study()
  res <- run_analysis(study, list(
    analyses = c("contingency", "cochran_q", "pairwise", "chisq", "ca", "pca", "ideal"),
    ideal_product_name = "Ideal",
    exclude_ideal_from_q = TRUE
  ))
  expect_equal(res$schema_version, "1.0")
  expect_equal(res$validation$n_panelists, 30)
  expect_equal(res$validation$n_products, 4)
  expect_equal(nrow(res$results$cochran_q), 4)
  expect_true(res$results$pairwise$computed)
  expect_false("Ideal" %in% as.character(res$results$pairwise$products))
  expect_true(res$results$chisq$computed)
  expect_true(res$results$ca$computed)
  expect_true(res$results$pca$computed)
  expect_true(res$results$ideal$computed)
})
