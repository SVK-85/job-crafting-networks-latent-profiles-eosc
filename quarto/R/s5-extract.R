#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏━  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┗┓  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S5 | Latent correlations for the seven-factor job crafting model       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Extract the latent factor correlations from M1
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Locate the Step 08 checks and parameter estimates for M1
extract_s5 <- function(files) {
  paths <- unname(files)
  read_m1 <- function(kind) {
    path <- paths[endsWith(paths, paste0(".Step08_JC21_M1_", kind, ".csv"))]
    if (length(path) != 1L)
      results_error("Missing or ambiguous S5 M1 export for ", kind)
    read.csv(path, stringsAsFactors = FALSE)
  }

  # 1.2 Require convergence, a successful post-fit check and a valid N
  checks <- read_m1("Checks")
  if (nrow(checks) != 1L ||
      !isTRUE(checks$converged) || !isTRUE(checks$post_check) ||
      !is.integer(checks$n_analyzed) || is.na(checks$n_analyzed) ||
      checks$n_analyzed <= 0L)
    results_error("Review the archived M1 checks before reporting S5.")

  # 1.3 Match each standardized covariance to its unadjusted test
  params <- read_m1("Parameters")
  fields <- c("lhs", "rhs", "std.all", "pvalue")
  if (!all(c("op", fields) %in% names(params)))
    results_error("Missing M1 parameter fields for S5.")
  factors <- unique(params$lhs[params$op == "=~"])
  pairs <- params[params$op == "~~" & params$lhs != params$rhs &
                    params$lhs %in% factors & params$rhs %in% factors, fields]

  # 1.4 Verify all 21 distinct pairs and the correlation and p-value ranges
  left <- match(pairs$lhs, factors)
  right <- match(pairs$rhs, factors)
  if (length(factors) != 7L || nrow(pairs) != choose(length(factors), 2L) ||
      anyDuplicated(cbind(pmin(left, right), pmax(left, right))) ||
      anyNA(pairs) || !all(is.finite(pairs$std.all)) ||
      any(abs(pairs$std.all) > 1) || !all(is.finite(pairs$pvalue)) ||
      any(pairs$pvalue < 0 | pairs$pvalue > 1))
    results_error(paste0(
      "S5 requires one valid standardized covariance and test ",
      "for every M1 factor pair."
    ))
  list(n = checks$n_analyzed, factors = factors, pairs = pairs)
}
