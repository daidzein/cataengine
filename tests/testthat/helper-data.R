# Hand-calculated example: 6 panelists x 3 products, one attribute.
# Column totals 5/4/1, N = 10, sum of squared row totals = 20
# Q = (k-1)(k*sum(C^2) - N^2) / (k*N - sum(R^2)) = 2*(126-100)/(30-20) = 5.2, df = 2
hand_matrix <- matrix(
  c(1,1,1,0,1,1,   1,0,1,1,1,0,   0,0,1,0,0,0),
  nrow = 6, dimnames = list(paste0("P", 1:6), c("A", "B", "C"))
)

# Synthetic dataset with 30 panelists x 4 products (including Ideal) x 4 attributes
make_synthetic_study <- function() {
  set.seed(42)
  panelists <- sprintf("P%02d", 1:30)
  products <- c("Prod_A", "Prod_B", "Prod_C", "Ideal")
  probs <- list(
    Sweet = c(Prod_A = 0.85, Prod_B = 0.45, Prod_C = 0.15, Ideal = 0.80),
    Salty = c(Prod_A = 0.25, Prod_B = 0.70, Prod_C = 0.65, Ideal = 0.40),
    Smoky = c(Prod_A = 0.10, Prod_B = 0.50, Prod_C = 0.85, Ideal = 0.75),
    Crisp = c(Prod_A = 0.80, Prod_B = 0.75, Prod_C = 0.30, Ideal = 0.90)
  )
  rows <- lapply(names(probs), function(a) {
    do.call(rbind, lapply(products, function(p) {
      data.frame(
        panelist = panelists,
        product = p,
        attribute = a,
        checked = stats::rbinom(length(panelists), 1, probs[[a]][[p]]),
        stringsAsFactors = FALSE
      )
    }))
  })
  do.call(rbind, rows)
}

# list(attribute = panelist x product matrix) -> long data frame
make_long <- function(arrays) {
  do.call(rbind, lapply(names(arrays), function(a) {
    m <- arrays[[a]]
    data.frame(
      panelist = rep(rownames(m), times = ncol(m)),
      product = rep(colnames(m), each = nrow(m)),
      attribute = a,
      checked = as.vector(m),
      stringsAsFactors = FALSE
    )
  }))
}

get_code <- function(expr) {
  tryCatch({ force(expr); NA_character_ }, cata_error = function(e) e$code)
}

base_settings <- validate_settings(list(analyses = c("contingency", "cochran_q", "chisq")))
