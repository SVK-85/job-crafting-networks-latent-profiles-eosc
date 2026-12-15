#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┣┫  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S8 | Pruned latent network edges and standard errors             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the edges of the pruned latent network model
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the Step 09 edge estimates and their fixed parameter flags
extract_s8 <- function(files) {
  edges <- read.csv(files[["09.38"]], stringsAsFactors = FALSE)
  if (!all(c("var1", "var2", "fixed", "est", "se", "p") %in% names(edges)) ||
      !is.logical(edges$fixed) || anyNA(edges[c("var1", "var2", "fixed")]))
    results_error("S8 requires node names and explicit logical fixed flags.")

  # 1.2 Count each unordered pair of seven nodes once and exclude self-loops
  nodes <- unique(c(edges$var1, edges$var2))
  i <- match(edges$var1, nodes)
  j <- match(edges$var2, nodes)
  if (length(nodes) != 7L || nrow(edges) != choose(length(nodes), 2L) ||
      any(i == j) || anyDuplicated(cbind(pmin(i, j), pmax(i, j))))
    results_error("S8 requires one row per distinct pair of seven nodes.")

  # 1.3 Require zero weights and missing tests for the 14 pruned edges
  fixed <- edges$fixed
  if (sum(fixed) != 14L || !all(is.finite(edges$est)) ||
      any(edges$est[fixed] != 0) ||
      !identical(is.na(edges$se), fixed) || !identical(is.na(edges$p), fixed) ||
      any(!is.finite(edges$se[!fixed]) | edges$se[!fixed] < 0) ||
      any(edges$p[!fixed] < 0 | edges$p[!fixed] > 1))
    results_error("S8 edge estimates, tests or fixed flags require review.")

  # 1.4 Obtain the sample size from the pruned model in the Step 09 checks
  checks <- read.csv(files[["09.4"]])
  n <- checks$N[checks$model == "LNM_Pruned"]
  if (length(n) != 1L || !is.finite(n) || n <= 0 || n != trunc(n))
    results_error("S8 requires a single sample size for the pruned LNM.")
  list(edges = edges, n = n)
}
