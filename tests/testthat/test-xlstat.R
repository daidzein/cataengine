test_that("CA reproduces XLSTAT eigenvalues on the BBQ snack contingency table", {
  tab <- t(matrix(c(
    29,29,17,15,13,15,14,17,17,10,12,11,12,6,9,
    30,29,20,17,20,11,16,18,27,8,17,15,15,9,13,
    29,28,25,15,12,28,29,22,26,12,19,23,23,7,15,
    30,29,17,14,13,22,18,17,23,12,16,18,17,7,16,
    30,29,20,12,14,12,19,19,23,8,15,15,15,10,11,
    29,30,9,7,8,2,2,5,9,7,10,3,5,4,6
  ), nrow = 6, byrow = TRUE,
  dimnames = list(
    c("Chitato Lite", "Chitato wive", "Ideal", "Japota", "Pota Bee", "Taro"),
    c("Rasa Asin", "Rasa Gurih", "Rasa Manis", "Rasa Asam", "Rasa Pedas",
      "Aroma Smoky", "Rasa Smoky", "Aroma Beef", "Rasa Beef",
      "Aroma Toasted Onion", "Rasa Toasted Onion", "Aroma Grilled", "Rasa Grilled",
      "Aroma Fatty", "Rasa Fatty")
  )))

  ca <- ca_on_contingency(tab)
  expect_true(ca$result$computed)
  xl_eig <- c(0.037456196789, 0.007620340332, 0.002203173714, 0.001881576974, 0.000532782325)
  xl_pct <- c(75.3736, 15.3345, 4.4335, 3.7863, 1.0721)
  expect_equal(ca$result$eigenvalues$eigenvalue, xl_eig, tolerance = 1e-6)
  expect_equal(ca$result$eigenvalues$variance_pct, xl_pct, tolerance = 1e-3)
})

test_that("engine reproduces the full XLSTAT reference run when validation/data_long.csv is present", {
  f <- test_path("..", "..", "validation", "data_long.csv")
  skip_if_not(file.exists(f), "validation/data_long.csv not found")

  d <- utils::read.csv(f, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                       colClasses = c(panelist = "character", product = "character",
                                      attribute = "character"))
  res <- run_analysis(d, list(
    analyses = c("contingency", "cochran_q", "pairwise", "chisq", "ca", "pca", "ideal"),
    ideal_product_name = "Ideal",
    pairwise_method = "sheskin",
    correction = "bonferroni"
  ))

  # Contingency table (spot checks from the XLSTAT table)
  ct <- res$results$contingency
  tab <- ct$values
  dimnames(tab) <- list(as.character(ct$rows), as.character(ct$cols))
  expect_equal(tab["Rasa Manis", "Chitato Lite"], 17)
  expect_equal(tab["Aroma Smoky", "Taro"], 2)
  expect_equal(tab["Rasa Beef", "Chitato wive"], 27)
  expect_equal(tab["Aroma Smoky", "Ideal"], 28)

  # Cochran's Q p-values, all 15 attributes (Ideal excluded)
  xl_p <- c(
    "Rasa Asin" = 0.55782540037107431, "Rasa Gurih" = 0.88741419172647873,
    "Rasa Manis" = 4.0801600557617279e-3, "Rasa Asam" = 1.0420734748504801e-2,
    "Rasa Pedas" = 7.0535529503401584e-3, "Aroma Smoky" = 7.8805034053885947e-8,
    "Rasa Smoky" = 6.1863850840948587e-6, "Aroma Beef" = 3.9201548050926682e-5,
    "Rasa Beef" = 7.6985547881047722e-7, "Aroma Toasted Onion" = 0.48119151678891681,
    "Rasa Toasted Onion" = 7.4887228022246122e-2, "Aroma Grilled" = 4.9454473892152073e-5,
    "Rasa Grilled" = 6.997217069891537e-3, "Aroma Fatty" = 0.16389249036345943,
    "Rasa Fatty" = 3.2176592205484522e-2
  )
  q <- res$results$cochran_q
  got <- stats::setNames(q$p_value, q$attribute)[names(xl_p)]
  expect_equal(unname(got), unname(xl_p), tolerance = 1e-6)

  # Hand-calculated check for Rasa Asin: Q = 3, df = 4
  expect_equal(q$q[q$attribute == "Rasa Asin"], 3, tolerance = 1e-8)
  expect_equal(q$df[q$attribute == "Rasa Asin"], 4)

  # Pairwise Sheskin letter groupings (all 15 attributes)
  xl_letters <- list(
    "Rasa Asin"           = c("a","a","a","a","a"),
    "Rasa Gurih"          = c("a","a","a","a","a"),
    "Rasa Manis"          = c("ab","b","ab","b","a"),
    "Rasa Asam"           = c("ab","b","ab","ab","a"),
    "Rasa Pedas"          = c("ab","b","ab","ab","a"),
    "Aroma Smoky"         = c("bc","ab","c","b","a"),
    "Rasa Smoky"          = c("b","b","b","b","a"),
    "Aroma Beef"          = c("b","b","b","b","a"),
    "Rasa Beef"           = c("ab","c","bc","bc","a"),
    "Aroma Toasted Onion" = c("a","a","a","a","a"),
    "Rasa Toasted Onion"  = c("a","a","a","a","a"),
    "Aroma Grilled"       = c("ab","b","b","b","a"),
    "Rasa Grilled"        = c("ab","b","b","b","a"),
    "Aroma Fatty"         = c("a","a","a","a","a"),
    "Rasa Fatty"          = c("ab","ab","b","ab","a")
  )
  pw <- res$results$pairwise
  prods <- as.character(pw$products)
  expect_equal(prods, c("Chitato Lite", "Chitato wive", "Japota", "Pota Bee", "Taro"))
  for (row in pw$table) {
    expect_equal(as.character(row$letters), xl_letters[[row$attribute]], info = row$attribute)
  }

  # Chi-square on the full table (Ideal included)
  cs <- res$results$chisq
  expect_equal(cs$statistic, 72.603036465151789, tolerance = 1e-6)
  expect_equal(cs$df, 70)
  expect_equal(cs$p_value, 0.39222014186192666, tolerance = 1e-6)

  # CA eigenvalues
  xl_eig <- c(0.037456196789, 0.007620340332, 0.002203173714, 0.001881576974, 0.000532782325)
  expect_equal(res$results$ca$eigenvalues$eigenvalue, xl_eig, tolerance = 1e-6)
})
