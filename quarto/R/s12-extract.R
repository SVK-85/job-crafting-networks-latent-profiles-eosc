#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃┏┛  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗━  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#    S12 | Average posterior probabilities and classification probabilities    #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Match the Step 12 classification summaries by solution and profile
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read APP, modal counts, fit indices and CP from the aggregate exports
extract_s12 <- function(files) {
  app <- read.csv(files[["12.19"]])
  counts <- read.csv(files[["12.2"]])
  fit <- read.csv(files[["12.18"]])
  cp <- read.csv(files[["12.20"]])
  size_fields <- c("Classes", "Class", "N", "Proportion")
  fit_fields <- c(
    "Model", "Classes", "n", "LogLik", "BIC", "prob_min", "prob_max"
  )
  if (!all(c("Model", size_fields, "APP") %in% names(app)) ||
      !all(size_fields %in% names(counts)) || !all(fit_fields %in% names(fit)))
    results_error("The S12 exports lack required fields.")

  # 1.2 Retain seven model fits and omit the trivial one-profile allocation
  app <- app[app$Model == 1 & app$Classes %in% 2:7, ]
  fit <- fit[fit$Model == 1, fit_fields]
  if (!identical(sort(fit$Classes), 1:7) || anyNA(fit) ||
      length(unique(fit$n)) != 1L || !all(is.finite(fit$BIC)) ||
      nrow(app) != sum(2:7) || nrow(counts) != nrow(app))
    results_error(
      "S12 requires seven Model 1 fits and 27 profiles for K = 2–7."
    )

  # 1.3 Match the 27 profiles and check modal counts against proportions
  n <- unique(fit$n)
  key <- function(x) paste(x$Classes, x$Class, sep = "/")
  if (anyDuplicated(key(counts)) || !setequal(key(app), key(counts)) ||
      !identical(app$Classes, rep(2:7, 2:7)) ||
      !identical(app$Class, sequence(2:7)))
    results_error("Review the original S12 solution and profile identifiers.")
  counts <- counts[match(key(app), key(counts)), ]
  if (anyNA(app[size_fields]) || anyNA(counts[size_fields]) ||
      any(app$N != counts$N) ||
      any(abs(app$Proportion - counts$Proportion) > 1e-12) ||
      any(abs(app$Proportion - app$N / n) > 1e-12))
    results_error("S12 profile counts or proportions differ across exports.")

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Verify classification probabilities for each candidate solution
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Align CP with APP and require both probabilities to lie in (0, 1]
  if (!identical(names(cp), c("Model", "Classes", "Class", "CP")) ||
      anyNA(cp) || !all(cp$Model == 1) || anyDuplicated(key(cp)) ||
      !setequal(key(app), key(cp)) || !all(cp$CP > 0 & cp$CP <= 1) ||
      !all(is.finite(app$APP) & app$APP > 0 & app$APP <= 1) || any(app$N <= 0))
    results_error("Unexpected profile probabilities in S12.")
  app$CP <- cp$CP[match(key(app), key(cp))]

  # 2.2 Recover each profile's posterior mass and check the exported CP range
  # APP divides the shared numerator by the modal count. CP divides it by
  # total posterior membership in the profile. These masses sum to n.
  for (k in 2:7) {
    x <- app[app$Classes == k, ]
    expected <- fit[fit$Classes == k, ]
    posterior <- x$N * x$APP / x$CP
    bounds <- c(expected$prob_min, expected$prob_max)
    if (sum(x$N) != n || abs(sum(posterior) - n) > n * 1e-8 ||
        any(abs(range(x$CP) - bounds) > 1e-8))
      results_error(
        "S12 profile counts, posterior masses or CP range differ for K = ", k
      )
  }

  # 2.3 Return all BIC minima so the display check can detect ties
  list(profiles = app, n = n, bic_min = fit$Classes[fit$BIC == min(fit$BIC)])
}
