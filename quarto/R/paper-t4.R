#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┳┓┏┓┳┓┓ ┏┓  ┏┓                                #
#                                ┃ ┣┫┣┫┃ ┣   ┃┃                                #
#                                ┻ ┛┗┻┛┗┛┗┛  ┗╋                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        BCH means, pairwise decisions and individual mean uncertainty         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Align the public BCH estimates with the two outcome scales
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
paper_t4 <- function(root) {
  # 1.1 Read the three Step 12 tables and the Step 10 scale summaries
  path <- file.path(root, "Step12_LPA_and_Auxiliary_Analyses")
  bch <- read.csv(file.path(path, "14.Step12_LCPA_BCH_Final_Table.csv"))
  pairs <- read.csv(file.path(path, "21.Step12_BCH_Pairwise_Comparisons.csv"))
  means <- read.csv(file.path(path, "23.Step12_BCH_Means_and_Pointwise_CI.csv"))
  scores <- read.csv(file.path(
    root, "Step10_Scores_and_Reliability",
    "2.Step10_Score_Descriptives_and_Reliability.csv"
  ))
  outcomes <- c("WAMI_total", "UWES3_total")
  labels <- yaml::read_yaml("editorial/profile-labels.yml", eval.expr = FALSE)
  ids <- LETTERS[1:5]
  cols <- paste0("Profile_", seq_along(ids), "_", ids)

  # 1.2 Require one mean for every combination of outcome and profile
  fields <- c(
    "Outcome", "Profile_number", "Mean_raw", "SE_mean_raw",
    "CI95_lower_raw_pointwise", "CI95_upper_raw_pointwise"
  )
  stopifnot(
    identical(names(means), fields), nrow(means) == 10L,
    all(vapply(means[2:6], is.numeric, TRUE)),
    all(is.finite(as.matrix(means[2:6]))), all(means$SE_mean_raw > 0),
    setequal(means$Outcome, outcomes),
    identical(names(labels), as.character(seq_along(ids))),
    !anyDuplicated(labels)
  )
  means <- means[order(match(means$Outcome, outcomes), means$Profile_number), ]
  if (!all(means$Outcome == rep(outcomes, each = length(ids))) ||
      !all(means$Profile_number == rep(seq_along(ids), length(outcomes))))
    stop("Check the outcome and profile identifiers in Step 12 export 23.")

  # 1.3 Check the valid samples and identify the original standard deviations
  stopifnot(
    all(c("Outcome", cols, "Overall_test", "Wald", "df", "N_valid",
          "N_missing", "omnibus_p_value", "omnibus_p_Holm") %in% names(bch)),
    nrow(bch) == 2L, setequal(bch$Outcome, outcomes),
    all(c("score", "sd", "N_valid", "N_missing") %in% names(scores)),
    !anyDuplicated(scores$score), all(outcomes %in% scores$score)
  )
  bch <- bch[match(outcomes, bch$Outcome), ]
  scores <- scores[match(outcomes, scores$score), ]
  stopifnot(
    all(is.finite(scores$sd) & scores$sd > 0),
    all(bch$N_valid > 0), all(bch$N_valid == trunc(bch$N_valid)),
    all(scores$N_valid == bch$N_valid), all(scores$N_missing == bch$N_missing)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Verify pointwise intervals and Holm-adjusted omnibus tests
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Check limits before rounding the original means or standard errors
  z <- stats::qnorm(.975)
  radius <- z * means$SE_mean_raw
  if (any(abs(means$Mean_raw - radius - means$CI95_lower_raw_pointwise) >
          1e-10) ||
      any(abs(means$Mean_raw + radius - means$CI95_upper_raw_pointwise) >
          1e-10))
    stop("Inconsistent pointwise limits for the Table 4 BCH means.")

  # 2.2 Verify the omnibus Wald tests and adjust across both outcomes
  check_holm <- function(raw, adj, expected) {
    stopifnot(
      all(raw > 0 & raw <= 1), all(adj >= raw & adj <= 1),
      all(abs(raw - expected) <= 1e-8 * raw),
      all(abs(stats::p.adjust(raw, method = "holm") - adj) <= 1e-10 * adj)
    )
  }
  stopifnot(
    all(is.finite(bch$Wald) & bch$Wald >= 0), all(bch$df == length(ids) - 1L)
  )
  check_holm(
    bch$omnibus_p_value, bch$omnibus_p_Holm,
    stats::pchisq(bch$Wald, bch$df, lower.tail = FALSE)
  )

  # 2.3 Require the twenty ordered comparisons and their test statistics
  stats <- c(
    "difference_z", "SE_difference_z", "Wald_z", "p_value", "p_Holm",
    "CI95_lower_z_pointwise", "CI95_upper_z_pointwise"
  )
  stopifnot(
    all(c("Outcome", "Profile_1", "Profile_2", "contrast", "df",
          "significant_Holm", stats) %in% names(pairs)),
    nrow(pairs) == 20L, setequal(pairs$Outcome, outcomes),
    all(is.finite(as.matrix(pairs[stats]))), all(pairs$df == Inf),
    all(pairs$SE_difference_z > 0), is.logical(pairs$significant_Holm)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Check all pairwise contrasts and derive the manuscript subscripts
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  outcome_block <- function(i) {
    # 3.1 Match every pair to the correct outcome and subtraction order
    x <- pairs[pairs$Outcome == outcomes[i], ]
    y <- means[means$Outcome == outcomes[i], ]
    targets <- utils::combn(ids, 2L)
    stopifnot(
      nrow(x) == ncol(targets),
      all(x$contrast == paste(x$Profile_1, x$Profile_2, sep = " - ")),
      setequal(x$contrast, paste(targets[1L, ], targets[2L, ], sep = " - "))
    )

    # 3.2 Standardize each difference using its own outcome scale
    a <- match(x$Profile_1, ids)
    b <- match(x$Profile_2, ids)
    delta <- (y$Mean_raw[a] - y$Mean_raw[b]) / scores$sd[i]
    margin <- z * x$SE_difference_z
    test <- delta / x$SE_difference_z
    if (any(abs(delta - x$difference_z) > 1e-10) ||
        any(abs(delta - margin - x$CI95_lower_z_pointwise) > 1e-10) ||
        any(abs(delta + margin - x$CI95_upper_z_pointwise) > 1e-10) ||
        any(abs(test - x$Wald_z) > 1e-10))
      stop("Table 4 contrasts differ from Step 12 export 21 for ", outcomes[i])
    check_holm(x$p_value, x$p_Holm, 2 * stats::pnorm(-abs(test)))
    stopifnot(all(x$significant_Holm == (x$p_Holm < .05)))

    # 3.3 Recover covariances from the mean and difference variances
    # Var(A - B) = Var(A) + Var(B) - 2 Cov(A, B). Use four linearly
    # independent contrasts against the final profile for the Wald test.
    # Contrasts alone cannot identify the SEs of individual means.
    # The file hash verifies integrity. The covariance check tests consistency.
    variance <- y$SE_mean_raw^2
    distance <- matrix(0, length(ids), length(ids))
    distance[cbind(a, b)] <- (x$SE_difference_z * scores$sd[i])^2
    cov <- (outer(variance, variance, "+") - distance - t(distance)) / 2
    contrast <- cbind(diag(length(ids) - 1L), -1)
    estimate <- contrast %*% y$Mean_raw
    joint <- contrast %*% cov %*% t(contrast)
    wald <- drop(crossprod(estimate, solve(joint, estimate)))
    if (min(eigen(cov, symmetric = TRUE, only.values = TRUE)$values) < -1e-10 ||
        abs(wald - bch$Wald[i]) > 1e-8)
      stop("Inconsistent BCH covariance or omnibus Wald test for ", outcomes[i])

    # 3.4 Match the rounded means and significant pair lists in export 14
    sig <- matrix(FALSE, length(ids), length(ids))
    sig[cbind(a, b)] <- x$significant_Holm
    sig <- sig | t(sig)
    suffix <- vapply(seq_along(ids), function(j) {
      other <- ids[sig[j, ]]
      if (!length(other)) return("")
      paste0(" [", paste(other, collapse = ","), "]")
    }, "")
    printed <- sprintf("%.2f", y$Mean_raw)
    original <- unlist(bch[i, cols], use.names = FALSE)
    if (!identical(original, paste0(printed, suffix)))
      stop("BCH means or annotations differ from Step 12 export 14.")

    # 3.5 Assign one shared letter per disjoint nonsignificant group
    signature <- apply(sig, 1L, paste0, collapse = "")
    ranked <- order(y$Mean_raw, decreasing = TRUE)
    groups <- match(signature, unique(signature[ranked]))
    if (!all(outer(groups, groups, "!=") == sig))
      stop("Table 4 requires overlapping letter groups for ", outcomes[i])
    cbind(
      paste0(printed, letters[groups]), sprintf("%.2f", y$SE_mean_raw),
      sprintf("[%.2f, %.2f]",
              y$CI95_lower_raw_pointwise, y$CI95_upper_raw_pointwise)
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Assemble the two header rows, five profiles and omnibus results
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Keep the two merged outcome headings in their manuscript order
  headers <- list(
    c("", "Meaningful work (WAMI)", "Work engagement (UWES-3)"),
    c("Job crafting profile", rep(c("M", "SE", "95% CI"), 2L))
  )
  blocks <- lapply(seq_along(outcomes), outcome_block)
  body <- lapply(seq_along(ids), function(j) {
    c(paste0("P", j, ". ", labels[[j]]), blocks[[1L]][j, ], blocks[[2L]][j, ])
  })

  # 4.2 Match each Wald statistic and marker to its public display string
  p <- bch$omnibus_p_Holm
  stars <- (p < .05) + (p < .01) + (p < .001)
  tests <- paste0(sprintf("%.2f", bch$Wald), strrep("*", stars))
  stopifnot(identical(tests, bch$Overall_test))
  summary_row <- function(label, values) {
    c(label, as.character(values[1L]), "", "", as.character(values[2L]), "", "")
  }
  label <- sprintf("Wald \u03c72 (df = %d)", bch$df[1L])
  c(headers, body, list(
    summary_row(label, tests), summary_row("Valid n", bch$N_valid)
  ))
}
