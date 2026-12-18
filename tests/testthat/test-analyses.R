test_that("contingency counts match the hand calculation", {
  tab <- contingency_matrix(make_long(list(sweet = hand_matrix)))
  expect_equal(unname(tab["sweet", ]), c(5, 4, 1))
})

test_that("Cochran's Q matches the hand calculation", {
  r <- cochran_q_by_attribute(make_long(list(sweet = hand_matrix)))$result
  expect_equal(r$q, 5.2, tolerance = 1e-8)
  expect_equal(r$df, 2)
  expect_equal(r$p_value, pchisq(5.2, 2, lower.tail = FALSE), tolerance = 1e-8)
})

test_that("Cochran's Q reports undefined cases instead of failing", {
  m <- hand_matrix; m[] <- 1   # everyone checked it for every product
  r <- cochran_q_by_attribute(make_long(list(sweet = m)))
  expect_true(is.na(r$result$q))
  expect_equal(r$warnings[[1]]$code, "Q_NOT_COMPUTED")
})

test_that("chi-square matches the hand calculation (no Yates correction)", {
  tab <- matrix(c(10, 20, 20, 10), 2, dimnames = list(c("a", "b"), c("X", "Y")))
  r <- chisq_on_contingency(tab)
  expect_equal(r$result$statistic, 20 / 3)   # 4 cells * 25/15
  expect_equal(r$result$df, 1)
  expect_length(r$warnings, 0)
})

test_that("pairwise Sheskin and McNemar produce valid letter groups and respect ordering", {
  study <- make_synthetic_study()
  q_data <- study[study$product != "Ideal", ]

  pw_s <- pairwise_by_attribute(q_data, alpha = 0.05, correction = "bonferroni", method = "sheskin")
  expect_true(pw_s$result$computed)
  expect_true(pw_s$result$custom_implementation_flag)
  expect_equal(length(pw_s$result$table), 4)
  expect_equal(as.character(pw_s$result$products), c("Prod_A", "Prod_B", "Prod_C"))

  # For Sweet: Prod_C (~0.15) should be significantly lower than Prod_A (~0.85)
  sweet_row <- pw_s$result$table[[which(vapply(pw_s$result$table, `[[`, "", "attribute") == "Sweet")]]
  names(sweet_row$letters) <- as.character(pw_s$result$products)
  expect_true(sweet_row$letters[["Prod_C"]] != sweet_row$letters[["Prod_A"]])

  pw_m <- pairwise_by_attribute(q_data, alpha = 0.05, correction = "holm", method = "mcnemar")
  expect_true(pw_m$result$computed)
  expect_false(pw_m$result$custom_implementation_flag)
  expect_equal(nrow(pw_m$result$pairs), 4 * 3)
})

test_that("CA and PCA compute valid eigenvalues and coordinates", {
  study <- make_synthetic_study()
  tab <- contingency_matrix(study)

  ca <- ca_on_contingency(tab)
  expect_true(ca$result$computed)
  expect_equal(ca$result$n_axes, 3)
  expect_equal(sum(ca$result$eigenvalues$variance_pct), 100, tolerance = 1e-4)
  expect_equal(nrow(ca$result$products), 4)
  expect_equal(nrow(ca$result$attributes), 4)

  pca <- pca_on_contingency(tab, n_panelists = 30)
  expect_true(pca$result$computed)
  expect_equal(nrow(pca$result$products), 4)
  expect_equal(nrow(pca$result$attributes), 4)
  expect_equal(sum(pca$result$eigenvalues$variance_pct), 100, tolerance = 1e-4)
})

test_that("ideal_difference computes distances and paired p-values", {
  study <- make_synthetic_study()
  id <- ideal_difference(study, ideal_product_name = "Ideal", alpha = 0.05, correction = "bonferroni")
  expect_true(id$result$computed)
  expect_equal(nrow(id$result$summary), 3)
  expect_equal(nrow(id$result$differences), 3 * 4)
  # Sorted ascending by Euclidean distance
  expect_true(all(diff(id$result$summary$euclidean_distance) >= 0))
})

test_that("make_json_safe replaces Inf and NaN", {
  s <- make_json_safe(list(a = c(1, Inf, NaN)))
  expect_equal(s$fixed, 2L)
  expect_equal(s$value$a, c(1, NA, NA))
})
