# Excel report generator using openxlsx.
# Writes a clean, multi-sheet workbook summarizing all completed CATA analyses.
write_excel_report <- function(res, path) {
  wb <- openxlsx::createWorkbook()

  hdr_style <- openxlsx::createStyle(
    fontName = "Segoe UI", fontSize = 10, textDecoration = "bold",
    fgFill = "#1F4E78", fontColour = "#FFFFFF",
    halign = "center", valign = "center", border = "Bottom"
  )
  sec_style <- openxlsx::createStyle(
    fontName = "Segoe UI", fontSize = 11, textDecoration = "bold",
    fontColour = "#1F4E78"
  )
  sig_style <- openxlsx::createStyle(
    fgFill = "#E8F5E9", textDecoration = "bold"
  )
  num3_style <- openxlsx::createStyle(numFmt = "0.000")
  num4_style <- openxlsx::createStyle(numFmt = "0.0000")
  pct_style <- openxlsx::createStyle(numFmt = "0.00")

  add_styled_table <- function(sheet, df, start_row = 1) {
    openxlsx::writeData(wb, sheet, df, startRow = start_row, headerStyle = hdr_style)
    openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(df)), widths = "auto")
    start_row + nrow(df) + 2L
  }

  # 1. Overview
  openxlsx::addWorksheet(wb, "Overview")
  v <- res$validation
  prov <- res$provenance
  s <- prov$settings
  overview_df <- data.frame(
    Field = c(
      "Engine Version", "R Version", "Timestamp", "Input File",
      "Panelists", "Products", "Attributes",
      "Alpha", "Pairwise Method", "Multiple-Comparison Correction",
      "Ideal Product Name", "Exclude Ideal from Cochran's Q & Pairwise"
    ),
    Value = c(
      as.character(prov$engine_version),
      as.character(prov$r_version),
      as.character(prov$timestamp),
      ifelse(is.na(prov$input_file), "", as.character(prov$input_file)),
      as.character(v$n_panelists),
      as.character(v$n_products),
      as.character(v$n_attributes),
      as.character(s$alpha),
      as.character(s$pairwise_method),
      as.character(s$correction),
      as.character(s$ideal_product_name),
      as.character(isTRUE(s$exclude_ideal_from_q))
    ),
    stringsAsFactors = FALSE
  )
  row_cursor <- add_styled_table(sheet = "Overview", df = overview_df, start_row = 1)

  if (!is.null(res$results$chisq)) {
    cs <- res$results$chisq
    openxlsx::writeData(wb, "Overview", "Chi-Square Test of Independence", startRow = row_cursor)
    openxlsx::addStyle(wb, "Overview", sec_style, rows = row_cursor, cols = 1)
    row_cursor <- row_cursor + 1L
    if (isTRUE(cs$computed)) {
      cs_df <- data.frame(
        Statistic = cs$statistic,
        df = cs$df,
        p_value = cs$p_value,
        Cells_Expected_Below_5 = cs$cells_expected_below_5,
        Total_Cells = cs$n_cells,
        Note = cs$note,
        stringsAsFactors = FALSE
      )
      row_cursor <- add_styled_table("Overview", cs_df, start_row = row_cursor)
    } else {
      openxlsx::writeData(wb, "Overview", paste("Not computed:", cs$note), startRow = row_cursor)
      row_cursor <- row_cursor + 2L
    }
  }

  if (length(res$warnings)) {
    openxlsx::writeData(wb, "Overview", "Warnings", startRow = row_cursor)
    openxlsx::addStyle(wb, "Overview", sec_style, rows = row_cursor, cols = 1)
    row_cursor <- row_cursor + 1L
    w_df <- data.frame(
      Code = vapply(res$warnings, function(w) w$code, character(1)),
      Message = vapply(res$warnings, function(w) w$message, character(1)),
      stringsAsFactors = FALSE
    )
    add_styled_table("Overview", w_df, start_row = row_cursor)
  }

  # 2. Contingency
  if (!is.null(res$results$contingency)) {
    openxlsx::addWorksheet(wb, "Contingency")
    ct <- res$results$contingency
    m <- ct$values
    colnames(m) <- as.character(ct$cols)
    df <- data.frame(Attribute = as.character(ct$rows), m, Total = rowSums(m), check.names = FALSE)
    tot_row <- c(list(Attribute = "Total"), as.list(colSums(m)), list(Total = sum(m)))
    df <- rbind(df, as.data.frame(tot_row, check.names = FALSE, stringsAsFactors = FALSE))
    add_styled_table("Contingency", df, start_row = 1)
    openxlsx::freezePane(wb, "Contingency", firstRow = TRUE, firstCol = TRUE)
  }

  # 3. Cochran's Q
  if (!is.null(res$results$cochran_q)) {
    openxlsx::addWorksheet(wb, "Cochran_Q")
    q <- res$results$cochran_q
    alpha <- as.numeric(s$alpha)
    q_df <- data.frame(
      Attribute = q$attribute,
      Q = q$q,
      df = q$df,
      p_value = q$p_value,
      Significant = ifelse(!is.na(q$p_value) & q$p_value < alpha, "yes", "no"),
      Note = ifelse(is.na(q$note), "", q$note),
      stringsAsFactors = FALSE
    )
    add_styled_table("Cochran_Q", q_df, start_row = 1)
    openxlsx::addStyle(wb, "Cochran_Q", num3_style, rows = 2:(nrow(q_df) + 1), cols = 2)
    openxlsx::addStyle(wb, "Cochran_Q", num4_style, rows = 2:(nrow(q_df) + 1), cols = 4)
    sig_rows <- which(q_df$Significant == "yes") + 1L
    if (length(sig_rows)) {
      openxlsx::addStyle(wb, "Cochran_Q", sig_style, rows = sig_rows, cols = 1:5, gridExpand = TRUE)
    }
    openxlsx::freezePane(wb, "Cochran_Q", firstRow = TRUE)
  }

  # 4. Pairwise
  if (!is.null(res$results$pairwise) && isTRUE(res$results$pairwise$computed)) {
    openxlsx::addWorksheet(wb, "Pairwise")
    pw <- res$results$pairwise
    prods <- as.character(pw$products)
    mat_rows <- lapply(pw$table, function(r) {
      vals <- sprintf("%.3f (%s)", as.numeric(r$proportions), as.character(r$letters))
      row_list <- c(list(Attribute = r$attribute), stats::setNames(as.list(vals), prods),
                    list(Critical_Diff = r$critical_difference))
      as.data.frame(row_list, check.names = FALSE, stringsAsFactors = FALSE)
    })
    pw_df <- do.call(rbind, mat_rows)
    next_r <- add_styled_table("Pairwise", pw_df, start_row = 1)
    openxlsx::writeData(wb, "Pairwise", paste("Method:", pw$method_citation), startRow = next_r)
    openxlsx::freezePane(wb, "Pairwise", firstRow = TRUE, firstCol = TRUE)
  }

  # 5. Correspondence Analysis
  if (!is.null(res$results$ca) && isTRUE(res$results$ca$computed)) {
    openxlsx::addWorksheet(wb, "CA")
    ca <- res$results$ca
    openxlsx::writeData(wb, "CA", "Eigenvalues & Explained Inertia", startRow = 1)
    openxlsx::addStyle(wb, "CA", sec_style, rows = 1, cols = 1)
    r1 <- add_styled_table("CA", ca$eigenvalues, start_row = 2)
    openxlsx::addStyle(wb, "CA", num4_style, rows = 3:(2 + nrow(ca$eigenvalues)), cols = 2)
    openxlsx::addStyle(wb, "CA", pct_style, rows = 3:(2 + nrow(ca$eigenvalues)), cols = 3:4, gridExpand = TRUE)

    openxlsx::writeData(wb, "CA", "Product Coordinates", startRow = r1)
    openxlsx::addStyle(wb, "CA", sec_style, rows = r1, cols = 1)
    r2 <- add_styled_table("CA", ca$products, start_row = r1 + 1L)

    openxlsx::writeData(wb, "CA", "Attribute Coordinates", startRow = r2)
    openxlsx::addStyle(wb, "CA", sec_style, rows = r2, cols = 1)
    add_styled_table("CA", ca$attributes, start_row = r2 + 1L)
  }

  # 6. PCA
  if (!is.null(res$results$pca) && isTRUE(res$results$pca$computed)) {
    openxlsx::addWorksheet(wb, "PCA")
    pca <- res$results$pca
    openxlsx::writeData(wb, "PCA", "Eigenvalues & Explained Variance", startRow = 1)
    openxlsx::addStyle(wb, "PCA", sec_style, rows = 1, cols = 1)
    r1 <- add_styled_table("PCA", pca$eigenvalues, start_row = 2)

    openxlsx::writeData(wb, "PCA", "Product Coordinates", startRow = r1)
    openxlsx::addStyle(wb, "PCA", sec_style, rows = r1, cols = 1)
    r2 <- add_styled_table("PCA", pca$products, start_row = r1 + 1L)

    openxlsx::writeData(wb, "PCA", "Attribute Loadings", startRow = r2)
    openxlsx::addStyle(wb, "PCA", sec_style, rows = r2, cols = 1)
    add_styled_table("PCA", pca$attributes, start_row = r2 + 1L)
  }

  # 7. Ideal Difference
  if (!is.null(res$results$ideal) && isTRUE(res$results$ideal$computed)) {
    openxlsx::addWorksheet(wb, "Ideal_Difference")
    id <- res$results$ideal
    openxlsx::writeData(wb, "Ideal_Difference",
                        paste("Distance to Ideal Product:", id$ideal_product), startRow = 1)
    openxlsx::addStyle(wb, "Ideal_Difference", sec_style, rows = 1, cols = 1)
    r1 <- add_styled_table("Ideal_Difference", id$summary, start_row = 2)

    openxlsx::writeData(wb, "Ideal_Difference", "Product vs. Ideal Differences (by Attribute)", startRow = r1)
    openxlsx::addStyle(wb, "Ideal_Difference", sec_style, rows = r1, cols = 1)
    add_styled_table("Ideal_Difference", id$differences, start_row = r1 + 1L)
  }

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
