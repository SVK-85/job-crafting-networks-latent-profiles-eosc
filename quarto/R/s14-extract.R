#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃┃┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗╋  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#     S14 | Pairwise BCH contrasts for meaningful work and work engagement     #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Link the BCH contrasts to the reported means and score scales
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
extract_s14 <- function(files) {
  # 1.1 Read the Step 12 contrasts and means with the Step 10 score summaries
  pairs <- read.csv(files[["12.21"]], stringsAsFactors = FALSE)
  reported <- read.csv(files[["12.14"]], stringsAsFactors = FALSE)
  scores <- read.csv(files[["10.2"]], stringsAsFactors = FALSE)
  outcomes <- c("WAMI_total", "UWES3_total")
  stats <- c(
    "difference_z", "SE_difference_z", "CI95_lower_z_pointwise",
    "CI95_upper_z_pointwise", "Wald_z", "p_value", "p_Holm"
  )
  if (nrow(pairs) != 20L || !all(stats %in% names(pairs)) ||
      !all(is.finite(as.matrix(pairs[stats]))) || !all(pairs$df == Inf) ||
      !setequal(pairs$Outcome, outcomes) || any(pairs$SE_difference_z <= 0) ||
      nrow(reported) != 2L || !setequal(reported$Outcome, outcomes) ||
      anyDuplicated(scores$score) || !all(outcomes %in% scores$score))
    results_error(
      "S14 requires complete BCH contrasts and reference statistics."
    )

  # 1.2 Define the ten profile pairs and the valid sample for each outcome
  keys <- utils::combn(LETTERS[1:5], 2L)
  ids <- paste(keys[1L, ], keys[2L, ], sep = " - ")
  reported <- reported[match(outcomes, reported$Outcome), ]
  sizes <- setNames(reported$N_valid, outcomes)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Verify each family of contrasts and restore original score units
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  blocks <- lapply(outcomes, function(outcome) {
    # 2.1 Preserve the direction of subtraction for every profile pair
    x <- pairs[pairs$Outcome == outcome, ]
    if (nrow(x) != 10L || !setequal(x$contrast, ids) ||
        !all(x$contrast == paste(x$Profile_1, x$Profile_2, sep = " - ")))
      results_error("Missing or reversed S14 contrast for ", outcome)
    x <- x[match(ids, x$contrast), ]

    # 2.2 Verify pointwise intervals and Holm adjustments by outcome
    z <- x$difference_z / x$SE_difference_z
    margin <- stats::qnorm(.975) * x$SE_difference_z
    probability <- 2 * stats::pnorm(-abs(z))
    adjusted <- stats::p.adjust(x$p_value, method = "holm")
    if (any(abs(z - x$Wald_z) > 1e-10) ||
        any(abs(x$difference_z - margin - x$CI95_lower_z_pointwise) > 1e-10) ||
        any(abs(x$difference_z + margin - x$CI95_upper_z_pointwise) > 1e-10) ||
        any(abs(probability - x$p_value) > 1e-8 * probability) ||
        any(abs(adjusted - x$p_Holm) > 1e-10 * adjusted) ||
        !all((adjusted < .05) == x$significant_Holm))
      results_error("S14 statistics or Holm comparisons differ for ", outcome)

    # 2.3 Match the reference SD to the sample used for each outcome
    score <- scores[scores$score == outcome, ]
    scale <- score$sd
    if (!is.finite(scale) || scale <= 0 ||
        !isTRUE(score$N_valid == sizes[[outcome]]))
      results_error("Invalid S14 scale or outcome sample size for ", outcome)

    # 2.4 Allow a difference of .01 when subtracting two rounded BCH means
    cols <- paste0("Profile_", 1:5, "_", LETTERS[1:5])
    cells <- unlist(
      reported[reported$Outcome == outcome, cols], use.names = FALSE
    )
    means <- setNames(as.numeric(sub(" .*", "", cells)), LETTERS[1:5])
    delta <- means[x$Profile_1] - means[x$Profile_2]
    if (any(abs(delta - scale * x$difference_z) > .01000001))
      results_error(
        "S14 contrast order or scaling differs from the BCH means for ",
        outcome
      )

    # 2.5 Use the SD alone because the mean cancels in a contrast
    data.frame(
      outcome = outcome, first = x$Profile_1, second = x$Profile_2,
      difference = scale * x$difference_z, se = scale * x$SE_difference_z,
      lower = scale * x$CI95_lower_z_pointwise,
      upper = scale * x$CI95_upper_z_pointwise,
      z = x$Wald_z, p = x$p_value, holm = adjusted
    )
  })
  list(pairs = do.call(rbind, blocks), n = sizes)
}
