# attribute x product matrix of citation counts
contingency_matrix <- function(data) {
  tab <- tapply(data$checked, list(data$attribute, data$product), sum)
  tab[is.na(tab)] <- 0L
  tab
}

# JSON-friendly form: explicit rows / cols / values
build_contingency <- function(tab) {
  list(rows = I(rownames(tab)), cols = I(colnames(tab)), values = unname(tab))
}

# Cochran's Q per attribute (panelists = blocks, products = treatments).
# Uses DescTools::CochranQTest when installed, otherwise coin::symmetry_test
# (asymptotic quadratic test, mathematically identical). Raw p-values; no
# correction across attributes.
cochran_q_by_attribute <- function(data) {
  warnings <- list()
  attributes <- sort(unique(data$attribute))
  use_desctools <- requireNamespace("DescTools", quietly = TRUE)

  rows <- lapply(attributes, function(a) {
    d <- data[data$attribute == a, ]
    m <- tapply(d$checked, list(d$panelist, d$product), sum)   # panelist x product
    storage.mode(m) <- "double"
    out <- list(attribute = a, q = NA_real_, df = NA_real_,
                p_value = NA_real_, note = NA_character_)

    # Q is 0/0 when every panelist answered identically across all products
    if (all(rowSums(m) %in% c(0, ncol(m)))) {
      out$note <- "Q is undefined: every panelist gave the same answer for all products."
      return(out)
    }

    if (use_desctools) {
      fit <- tryCatch(DescTools::CochranQTest(m), error = function(e) e)
      if (inherits(fit, "error")) {
        out$note <- paste("Test failed:", conditionMessage(fit))
        return(out)
      }
      out$q <- unname(fit$statistic)
      out$df <- unname(fit$parameter)
      out$p_value <- fit$p.value
    } else {
      df_long <- data.frame(
        panelist = factor(d$panelist),
        product = factor(d$product),
        checked = as.numeric(d$checked)
      )
      fit <- tryCatch(
        coin::symmetry_test(checked ~ product | panelist, data = df_long,
                            teststat = "quad", distribution = "asymptotic"),
        error = function(e) e
      )
      if (inherits(fit, "error")) {
        out$note <- paste("Test failed:", conditionMessage(fit))
        return(out)
      }
      out$q <- as.numeric(coin::statistic(fit))
      out$df <- as.numeric(ncol(m) - 1L)
      out$p_value <- as.numeric(coin::pvalue(fit))
    }
    out
  })

  result <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  skipped <- result$attribute[!is.na(result$note)]
  if (length(skipped)) {
    warnings[[1]] <- list(code = "Q_NOT_COMPUTED", message = sprintf(
      "Cochran's Q could not be computed for: %s. See the note column.",
      paste(skipped, collapse = ", ")))
  }
  list(result = result, warnings = warnings)
}

# Pairwise comparisons after Cochran's Q with compact letter display.
#
# Method "sheskin" (default, matches XLSTAT's Sheskin critical difference procedure):
#   Sheskin, D. J. (2004). Handbook of Parametric and Nonparametric Statistical
#   Procedures (3rd ed.), Test 26, Section VI.
#   SE = sqrt(2 * (k * sum(L_i) - sum(L_i^2)) / (n^2 * k * (k - 1))),
#   z_ab = |p_a - p_b| / SE, raw two-sided p = 2 * Phi(-z_ab), adjusted with
#   stats::p.adjust(..., method = correction). With correction = "bonferroni",
#   this reproduces XLSTAT's critical difference threshold identically.
#
# Method "mcnemar":
#   Exact two-sided paired binomial McNemar test on discordant pairs (b, c)
#   per product pair, adjusted with stats::p.adjust(..., method = correction).
#
# Letter groupings are computed with multcompView::multcompLetters (Piepho, 2004)
# with products ordered ascending by proportion so 'a' denotes the lowest group
# (matching XLSTAT's convention).
pairwise_by_attribute <- function(data, alpha = 0.05, correction = "bonferroni",
                                  method = "sheskin") {
  warnings <- list()
  attributes <- sort(unique(data$attribute))
  products <- sort(unique(data$product))
  k <- length(products)

  if (k < 2) {
    return(list(
      result = list(
        computed = FALSE,
        method = method,
        correction = correction,
        alpha = alpha,
        note = "At least 2 products are required for pairwise comparisons."
      ),
      warnings = list(list(
        code = "PAIRWISE_NOT_COMPUTED",
        message = "Pairwise comparisons skipped: fewer than 2 products."
      ))
    ))
  }

  citation_text <- if (method == "sheskin") {
    paste0(
      "Sheskin critical difference procedure (Sheskin, 2004, Handbook of Parametric ",
      "and Nonparametric Statistical Procedures, Test 26, Sec. VI) implemented from the ",
      "published formula with ", correction, " adjustment; letter groupings via ",
      "multcompView::multcompLetters (Piepho, 2004)."
    )
  } else {
    paste0(
      "Exact pairwise McNemar binomial tests (stats::binom.test) with ",
      correction, " adjustment; letter groupings via multcompView::multcompLetters (Piepho, 2004)."
    )
  }

  table_rows <- list()
  pair_frames <- list()
  no_var_attrs <- character(0)

  for (a in attributes) {
    d <- data[data$attribute == a, ]
    m <- tapply(d$checked, list(d$panelist, d$product), sum)
    m <- m[, products, drop = FALSE]
    storage.mode(m) <- "double"
    n <- nrow(m)
    props <- colMeans(m)

    # Sort products ascending by proportion (tie-break alphabetically) for XLSTAT letter order
    ord <- order(props, products)
    p_ord <- props[ord]
    prod_ord <- names(p_ord)

    idx <- utils::combn(k, 2)
    n_pairs <- ncol(idx)

    cd_val <- NA_real_
    note_val <- NA_character_
    p_raw <- rep(1.0, n_pairs)
    diffs <- numeric(n_pairs)

    if (method == "sheskin") {
      row_sums <- rowSums(m)
      denom <- k * sum(row_sums) - sum(row_sums^2)
      if (denom <= 0) {
        no_var_attrs <- c(no_var_attrs, a)
        note_val <- "No within-panelist variation across products; all products share group 'a'."
        for (i in seq_len(n_pairs)) {
          diffs[i] <- abs(p_ord[idx[1, i]] - p_ord[idx[2, i]])
        }
      } else {
        se <- sqrt(2 * denom / (n^2 * k * (k - 1)))
        for (i in seq_len(n_pairs)) {
          diffs[i] <- abs(p_ord[idx[1, i]] - p_ord[idx[2, i]])
          p_raw[i] <- 2 * stats::pnorm(-diffs[i] / se)
        }
        if (correction == "bonferroni") {
          cd_val <- stats::qnorm(1 - alpha / (k * (k - 1))) * se
        } else if (correction == "none") {
          cd_val <- stats::qnorm(1 - alpha / 2) * se
        }
      }
    } else {
      for (i in seq_len(n_pairs)) {
        p1 <- prod_ord[idx[1, i]]
        p2 <- prod_ord[idx[2, i]]
        diffs[i] <- abs(p_ord[idx[1, i]] - p_ord[idx[2, i]])
        b_cnt <- sum(m[, p1] == 1 & m[, p2] == 0)
        c_cnt <- sum(m[, p1] == 0 & m[, p2] == 1)
        if (b_cnt + c_cnt == 0) {
          p_raw[i] <- 1.0
        } else {
          p_raw[i] <- stats::binom.test(b_cnt, b_cnt + c_cnt, p = 0.5)$p.value
        }
      }
    }

    p_adj <- stats::p.adjust(p_raw, method = correction)

    pmat <- matrix(1, k, k, dimnames = list(prod_ord, prod_ord))
    for (i in seq_len(n_pairs)) {
      pmat[idx[1, i], idx[2, i]] <- p_adj[i]
      pmat[idx[2, i], idx[1, i]] <- p_adj[i]
    }

    cld <- multcompView::multcompLetters(pmat, threshold = alpha)
    letters_vec <- if (is.list(cld)) cld$Letters else cld
    letters_out <- unname(as.character(letters_vec[products]))

    table_rows[[length(table_rows) + 1]] <- list(
      attribute = a,
      proportions = as.numeric(unname(props[products])),
      letters = I(letters_out),
      critical_difference = cd_val,
      note = note_val
    )

    pair_frames[[length(pair_frames) + 1]] <- data.frame(
      attribute = rep(a, n_pairs),
      product_1 = prod_ord[idx[1, ]],
      product_2 = prod_ord[idx[2, ]],
      diff = as.numeric(diffs),
      p_raw = as.numeric(p_raw),
      p_adj = as.numeric(p_adj),
      significant = p_adj < alpha,
      stringsAsFactors = FALSE
    )
  }

  if (length(no_var_attrs)) {
    warnings[[length(warnings) + 1]] <- list(
      code = "PAIRWISE_NO_VARIATION",
      message = sprintf(
        "No within-panelist variation across products for: %s. All products share group 'a'.",
        paste(no_var_attrs, collapse = ", ")
      )
    )
  }

  list(
    result = list(
      computed = TRUE,
      method = method,
      correction = correction,
      alpha = alpha,
      custom_implementation_flag = (method == "sheskin"),
      method_citation = citation_text,
      products = I(products),
      table = table_rows,
      pairs = do.call(rbind, pair_frames)
    ),
    warnings = warnings
  )
}

# Chi-square test of independence on the attribute x product count table.
chisq_on_contingency <- function(tab) {
  skip <- function(msg) list(
    result = list(computed = FALSE, note = msg),
    warnings = list(list(code = "CHISQ_NOT_COMPUTED", message = paste("Chi-square was skipped:", msg)))
  )
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    return(skip("it needs at least 2 attributes and 2 products."))
  }
  if (any(colSums(tab) == 0)) {
    return(skip("at least one product received no citations at all."))
  }

  # correct = FALSE so 2x2 tables are not silently Yates-corrected
  fit <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  low <- sum(fit$expected < 5)
  warnings <- list()
  if (low > 0) {
    warnings[[1]] <- list(code = "LOW_EXPECTED_COUNTS", message = sprintf(
      "%d of %d cells have an expected count below 5; the chi-square approximation may be unreliable.",
      low, length(fit$expected)))
  }
  list(
    result = list(
      computed = TRUE,
      statistic = unname(fit$statistic),
      df = unname(fit$parameter),
      p_value = fit$p.value,
      cells_expected_below_5 = low,
      n_cells = length(fit$expected),
      note = "Treats citation counts as independent observations; the same panelists rate every product, so interpret with caution."
    ),
    warnings = warnings
  )
}

# Correspondence Analysis via FactoMineR::CA on the attribute x product contingency table.
ca_on_contingency <- function(tab) {
  skip <- function(msg) list(
    result = list(computed = FALSE, note = msg),
    warnings = list(list(code = "CA_NOT_COMPUTED", message = paste("Correspondence analysis was skipped:", msg)))
  )
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    return(skip("it needs at least 2 attributes and 2 products."))
  }
  if (any(rowSums(tab) == 0) || any(colSums(tab) == 0)) {
    return(skip("at least one attribute or product has zero total citations."))
  }

  max_axes <- min(nrow(tab) - 1L, ncol(tab) - 1L)
  fit <- tryCatch(
    FactoMineR::CA(tab, ncp = max_axes, graph = FALSE),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(skip(paste("FactoMineR::CA failed:", conditionMessage(fit))))
  }

  eig_mat <- fit$eig
  n_axes <- nrow(eig_mat)
  axis_names <- paste0("F", seq_len(n_axes))

  eig_df <- data.frame(
    axis = axis_names,
    eigenvalue = as.numeric(eig_mat[, 1]),
    variance_pct = as.numeric(eig_mat[, 2]),
    cumulative_pct = as.numeric(eig_mat[, 3]),
    stringsAsFactors = FALSE
  )

  n_coord <- ncol(fit$col$coord)
  coord_names <- paste0("F", seq_len(n_coord))

  prod_coords <- as.data.frame(fit$col$coord[, seq_len(n_coord), drop = FALSE])
  colnames(prod_coords) <- coord_names
  prod_coords <- cbind(name = rownames(fit$col$coord), prod_coords, stringsAsFactors = FALSE)
  rownames(prod_coords) <- NULL

  attr_coords <- as.data.frame(fit$row$coord[, seq_len(n_coord), drop = FALSE])
  colnames(attr_coords) <- coord_names
  attr_coords <- cbind(name = rownames(fit$row$coord), attr_coords, stringsAsFactors = FALSE)
  rownames(attr_coords) <- NULL

  list(
    result = list(
      computed = TRUE,
      n_axes = n_axes,
      eigenvalues = eig_df,
      products = prod_coords,
      attributes = attr_coords
    ),
    warnings = list()
  )
}

# Principal Component Analysis via FactoMineR::PCA on product x attribute citation proportions.
pca_on_contingency <- function(tab, n_panelists) {
  skip <- function(msg) list(
    result = list(computed = FALSE, note = msg),
    warnings = list(list(code = "PCA_NOT_COMPUTED", message = paste("PCA was skipped:", msg)))
  )
  warnings <- list()

  mat <- t(tab) / as.numeric(n_panelists)   # products x attributes
  if (nrow(mat) < 2 || ncol(mat) < 2) {
    return(skip("it needs at least 2 products and 2 attributes."))
  }

  sds <- apply(mat, 2, stats::sd)
  zero_var <- colnames(mat)[is.na(sds) | sds == 0]
  if (length(zero_var)) {
    mat <- mat[, !(colnames(mat) %in% zero_var), drop = FALSE]
    warnings[[length(warnings) + 1]] <- list(
      code = "PCA_CONSTANT_ATTRIBUTES",
      message = sprintf(
        "%d attribute(s) had identical citation rates across all products and were excluded from PCA: %s.",
        length(zero_var), paste(zero_var, collapse = ", ")
      )
    )
  }
  if (ncol(mat) < 2) {
    return(skip("fewer than 2 attributes vary across products."))
  }

  max_axes <- min(nrow(mat) - 1L, ncol(mat))
  fit <- tryCatch(
    FactoMineR::PCA(mat, scale.unit = TRUE, ncp = max_axes, graph = FALSE),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(skip(paste("FactoMineR::PCA failed:", conditionMessage(fit))))
  }

  eig_mat <- fit$eig
  n_axes <- nrow(eig_mat)
  axis_names <- paste0("PC", seq_len(n_axes))

  eig_df <- data.frame(
    axis = axis_names,
    eigenvalue = as.numeric(eig_mat[, 1]),
    variance_pct = as.numeric(eig_mat[, 2]),
    cumulative_pct = as.numeric(eig_mat[, 3]),
    stringsAsFactors = FALSE
  )

  n_coord <- ncol(fit$ind$coord)
  coord_names <- paste0("PC", seq_len(n_coord))

  prod_coords <- as.data.frame(fit$ind$coord[, seq_len(n_coord), drop = FALSE])
  colnames(prod_coords) <- coord_names
  prod_coords <- cbind(name = rownames(fit$ind$coord), prod_coords, stringsAsFactors = FALSE)
  rownames(prod_coords) <- NULL

  attr_coords <- as.data.frame(fit$var$coord[, seq_len(n_coord), drop = FALSE])
  colnames(attr_coords) <- coord_names
  attr_coords <- cbind(name = rownames(fit$var$coord), attr_coords, stringsAsFactors = FALSE)
  rownames(attr_coords) <- NULL

  list(
    result = list(
      computed = TRUE,
      n_axes = n_axes,
      scaled = TRUE,
      eigenvalues = eig_df,
      products = prod_coords,
      attributes = attr_coords
    ),
    warnings = warnings
  )
}

# Ideal difference analysis: compares each non-ideal product against the Ideal product
# using citation proportion differences (product - ideal) and exact paired McNemar
# binomial tests across panelists, plus Euclidean and mean-absolute profile distance.
ideal_difference <- function(data, ideal_product_name = "Ideal",
                             alpha = 0.05, correction = "bonferroni") {
  products <- sort(unique(data$product))
  if (!(ideal_product_name %in% products)) {
    return(list(
      result = list(
        computed = FALSE,
        note = sprintf("Ideal product '%s' not found in data.", ideal_product_name)
      ),
      warnings = list(list(
        code = "IDEAL_NOT_COMPUTED",
        message = sprintf("Ideal difference skipped: '%s' not found.", ideal_product_name)
      ))
    ))
  }

  other_products <- setdiff(products, ideal_product_name)
  attributes <- sort(unique(data$attribute))
  panelists <- sort(unique(data$panelist))
  n_pan <- length(panelists)

  diff_frames <- list()
  summary_rows <- list()

  for (p in other_products) {
    rows_p <- lapply(attributes, function(a) {
      d_p <- data[data$product == p & data$attribute == a, ]
      d_i <- data[data$product == ideal_product_name & data$attribute == a, ]
      v_p <- d_p$checked[match(panelists, d_p$panelist)]
      v_i <- d_i$checked[match(panelists, d_i$panelist)]

      prop_p <- mean(v_p)
      prop_i <- mean(v_i)
      diff_val <- prop_p - prop_i
      b_above <- sum(v_p == 1L & v_i == 0L)
      c_below <- sum(v_p == 0L & v_i == 1L)
      p_raw <- if (b_above + c_below == 0L) {
        1.0
      } else {
        stats::binom.test(b_above, b_above + c_below, p = 0.5)$p.value
      }
      data.frame(
        product = p,
        attribute = a,
        prop_product = prop_p,
        prop_ideal = prop_i,
        diff = diff_val,
        count_above_ideal = b_above,
        count_below_ideal = c_below,
        p_raw = p_raw,
        stringsAsFactors = FALSE
      )
    })
    df_p <- do.call(rbind, rows_p)
    df_p$p_adj <- stats::p.adjust(df_p$p_raw, method = correction)
    df_p$significant <- df_p$p_adj < alpha
    diff_frames[[length(diff_frames) + 1]] <- df_p

    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      product = p,
      euclidean_distance = sqrt(sum(df_p$diff^2)),
      mean_abs_diff = mean(abs(df_p$diff)),
      n_sig_diffs = sum(df_p$significant),
      n_attributes = nrow(df_p),
      stringsAsFactors = FALSE
    )
  }

  summary_df <- do.call(rbind, summary_rows)
  summary_df <- summary_df[order(summary_df$euclidean_distance, summary_df$product), , drop = FALSE]
  rownames(summary_df) <- NULL

  list(
    result = list(
      computed = TRUE,
      ideal_product = ideal_product_name,
      n_panelists = n_pan,
      alpha = alpha,
      correction = correction,
      summary = summary_df,
      differences = do.call(rbind, diff_frames)
    ),
    warnings = list()
  )
}
