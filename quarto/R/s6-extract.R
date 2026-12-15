#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┣┓  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S6 | Confirmatory factor and latent network model fit             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the CFA and latent network model comparison
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the six CFA models and the pruned LNM from Step 09
extract_s6 <- function(files) {
  fit <- read.csv(files[["09.20"]], stringsAsFactors = FALSE)
  fields <- c(
    "N", "npar", "chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "rmsea.ci.lower.robust",
    "rmsea.ci.upper.robust", "srmr", "AIC", "BIC", "Min_Residual_Variance"
  )
  required <- c(
    "model", fields, "Computed", "Converged", "Admissible",
    "Delta_AIC", "Delta_BIC"
  )
  if (!all(required %in% names(fit)) || anyDuplicated(fit$model) ||
      !setequal(fit$model, c(paste0("M", 1:6), "LNM_Pruned")) ||
      !all(vapply(
        fit[fields], function(x) is.numeric(x) && all(is.finite(x)), TRUE
      )))
    results_error("Missing or invalid model statistics in the S6 comparison.")

  # 1.2 Verify convergence, sample size, scaled tests and robust intervals
  if (!isTRUE(all(fit$Computed & fit$Converged)) ||
      length(unique(fit$N)) != 1L ||
      any(fit$N <= 0 | fit$N != trunc(fit$N) | fit$npar != trunc(fit$npar) |
          fit$df.scaled != trunc(fit$df.scaled) |
          fit$pvalue.scaled < 0 | fit$pvalue.scaled >= .001 |
          fit$rmsea.ci.lower.robust > fit$rmsea.robust |
          fit$rmsea.robust > fit$rmsea.ci.upper.robust))
    results_error("S6 sample, scaled tests or robust intervals require review.")

  # 1.3 Confirm that only M6 is inadmissible and lacks AIC and BIC changes
  m6 <- fit$model == "M6"
  if (!identical(!fit$Admissible, m6) || fit$Min_Residual_Variance[m6] >= 0 ||
      !identical(is.na(fit$Delta_AIC), m6) ||
      !identical(is.na(fit$Delta_BIC), m6))
    results_error("The S6 comparison no longer supports the M6 specific note.")

  # 1.4 Recover the psychonetrics version from the Step 00 package log
  versions <- readLines(files[["00.3"]],
                        warn = FALSE, encoding = "UTF-8")
  package <- grep("^psychonetrics[[:space:]]+", trimws(versions), value = TRUE)
  version <- sub("^psychonetrics[[:space:]]+", "", package)
  if (!identical(version, "0.17.8"))
    results_error("Review the psychonetrics version in S6.")
  list(fit = fit, version = version)
}
