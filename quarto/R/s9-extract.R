#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┗┫  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         S9 | Score distributions and internal consistency estimates          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the nine summed scores exported by Step 10
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Identify the count, distribution and internal consistency fields
extract_s9 <- function(files) {
  scores <- read.csv(files[["10.2"]], stringsAsFactors = FALSE)
  counts <- c(
    "n_items", "N_total", "N_valid", "N_missing", "min", "max", "omega_factors"
  )
  fields <- c(
    counts, "missing_percent", "mean", "sd", "skewness", "kurtosis",
    "cronbach_alpha_raw", "mcdonald_omega_total"
  )

  # 1.2 Require one complete numeric summary per score and integer counts
  if (!all(c("score", fields) %in% names(scores)) ||
      nrow(scores) != 9L || anyNA(scores$score) ||
      anyDuplicated(scores$score) ||
      !all(vapply(
        scores[fields], function(x) is.numeric(x) && all(is.finite(x)),
        logical(1)
      )) ||
      !all(vapply(scores[counts], function(x) all(x == trunc(x)), logical(1))))
    results_error(
      "S9 requires nine distinct score summaries and complete numeric fields."
    )

  # 1.3 Reconcile valid and missing counts and check the observed ranges
  # The omega estimates use three factors for the WAMI and one elsewhere.
  n <- unique(scores$N_total)
  if (length(n) != 1L || n <= 0 || any(scores$n_items <= 0) ||
      any(scores$N_valid <= 0 | scores$N_missing < 0 |
          scores$N_valid + scores$N_missing != n) ||
      any(abs(scores$missing_percent - 100 * scores$N_missing / n) > 1e-8) ||
      any(scores$min > scores$mean | scores$mean > scores$max |
          scores$sd < 0) ||
      any(scores$omega_factors != ifelse(scores$score == "WAMI_total", 3L, 1L)))
    results_error(paste0(
      "S9 counts, missing percentages, score ranges or omega specifications ",
      "require review."
    ))
  list(scores = scores, n = n)
}
