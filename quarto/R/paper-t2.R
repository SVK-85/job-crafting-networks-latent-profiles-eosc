#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┳┓┏┓┳┓┓ ┏┓  ┏┓                                #
#                                ┃ ┣┫┣┫┃ ┣   ┏┛                                #
#                                ┻ ┛┗┻┛┗┛┗┛  ┗━                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Descriptive statistics, reliability and Pearson correlations         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Align the Step 10 score summaries and Step 11 Pearson correlations
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Identify the nine summed scores in manuscript order
paper_t2 <- function(root) {
  labels <- c(
    JCQ_TC = "TC", JCQ_CC = "CC", JCQ_RC = "RC", JCS_ISJR = "ISJR",
    JCS_DHJD = "DHJD", JCS_ISOJR = "ISOJR", JCS_ICJD = "ICJD",
    WAMI_total = "Meaningful work", UWES3_total = "Work engagement"
  )
  scores <- utils::read.csv(file.path(
    root, "Step10_Scores_and_Reliability",
    "2.Step10_Score_Descriptives_and_Reliability.csv"
  ), stringsAsFactors = FALSE)
  pairs <- utils::read.csv(file.path(
    root, "Step11_Zero_Order_Pearson_Correlations",
    "1.Step11_Zero_Order_Pearson_Correlations.csv"
  ), stringsAsFactors = FALSE)

  # 1.2 Check the scale-specific counts and reliability estimates
  complete <- function(x, fields) {
    all(fields %in% names(x)) && all(vapply(x[fields], function(v) {
      is.numeric(v) && all(is.finite(v))
    }, logical(1)))
  }
  fields <- c("N_total", "N_valid", "N_missing", "mean", "sd",
              "cronbach_alpha_raw", "mcdonald_omega_total")
  if (anyDuplicated(scores$score) || !setequal(scores$score, names(labels)) ||
      !complete(scores, fields) || length(unique(scores$N_total)) != 1L ||
      any(scores$N_valid <= 0 | scores$N_missing < 0 | scores$sd < 0 |
          scores$N_valid + scores$N_missing != scores$N_total)) {
    stop("Review the nine Step 10 summaries used in Table 2.")
  }
  x <- scores[match(names(labels), scores$score), ]

  # 1.3 Match every pair by identifier and check its sample size
  ids <- seq_along(labels)
  keys <- utils::combn(ids, 2L)
  i <- keys[1L, ]
  j <- keys[2L, ]
  targets <- paste(names(labels)[i], names(labels)[j], sep = "-")
  if (anyDuplicated(pairs$pair) || !setequal(pairs$pair, targets) ||
      !complete(pairs, c("n", "r", "p"))) {
    stop("Table 2 requires one complete record for each Pearson correlation.")
  }
  y <- pairs[match(targets, pairs$pair), ]
  if (any(abs(y$r) > 1 | y$p < 0 | y$p > 1 | y$n <= 0 | y$n != trunc(y$n) |
          y$n > pmin(x$N_valid[i], x$N_valid[j]) |
          y$n < x$N_valid[i] + x$N_valid[j] - x$N_total[1L])) {
    stop("Table 2 has inconsistent coefficients, p values or pair counts.")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Combine descriptive statistics and the lower correlation triangle
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Apply strict thresholds to the original two-tailed probabilities
  stars <- rowSums(outer(y$p, c(.05, .01, .001), "<"))
  coefficient <- function(v) {
    value <- sub("^(-?)0[.]", "\\1.", sprintf("%.2f", v))
    sub("^-", "−", value)
  }
  triangle <- matrix("", length(ids), length(ids))
  diag(triangle) <- "—"
  triangle[cbind(j, i)] <- paste0(coefficient(y$r), strrep("*", stars))

  # 2.2 Retain the leading zero for means and standard deviations
  header <- c("Variable", "M", "SD", "α", "ω", as.character(ids))
  rows <- cbind(
    paste0(ids, ". ", labels), sprintf("%.2f", x$mean), sprintf("%.2f", x$sd),
    coefficient(x$cronbach_alpha_raw), coefficient(x$mcdonald_omega_total),
    triangle
  )
  c(list(header), lapply(ids, function(k) unname(rows[k, ])))
}
