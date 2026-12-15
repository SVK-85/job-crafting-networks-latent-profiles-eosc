#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃┃┫  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S10 | Pearson correlations among the nine scale scores            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the Pearson correlations exported by Step 11
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Require complete estimates for 36 distinct pairs of scores
extract_s10 <- function(files) {
  x <- read.csv(files[["11.1"]], stringsAsFactors = FALSE)
  fields <- c("n", "r", "lower", "upper", "p")
  if (!all(c("pair", fields) %in% names(x)) || nrow(x) != 36L ||
      anyNA(x$pair) || anyDuplicated(x$pair) ||
      !all(vapply(
        x[fields], function(v) is.numeric(v) && all(is.finite(v)), logical(1)
      )))
    results_error(
      "S10 requires 36 distinct pairs with complete Step 11 estimates."
    )

  # 1.2 Check pairwise sample sizes, p values and confidence limits
  if (any(x$n != trunc(x$n) | x$n <= 0) || any(x$p < 0 | x$p > 1) ||
      any(x$lower < -1 | x$lower > x$r | x$r > x$upper | x$upper > 1))
    results_error(
      "Review the archived S10 pair sizes, confidence limits or probabilities."
    )

  # 1.3 Check each pairwise count against the total sample used in Table S9
  total <- unique(read.csv(files[["10.2"]])[["N_total"]])
  if (length(total) != 1L || !is.finite(total) || total != trunc(total) ||
      any(x$n > total))
    results_error("The S10 note requires a consistent overall sample size.")
  list(pairs = x, total = total)
}
