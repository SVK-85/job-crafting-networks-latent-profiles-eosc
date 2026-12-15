#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓━┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓ ┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛ ╹  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#   S7 | Loadings and marker constraints in the pruned latent network model    #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the loading matrix of the pruned latent network model
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the 21-by-7 loading matrix exported in Step 09
extract_s7 <- function(files) {
  params <- read.csv(files[["09.37"]])
  fields <- c("var1", "var2", "fixed", "est", "std", "se_std")
  if (!all(c("matrix", fields) %in% names(params)))
    results_error("Missing S7 loading fields.")
  lambda <- params[params$matrix == "lambda", fields]
  if (!is.logical(lambda$fixed) ||
      anyNA(lambda[c("var1", "var2", "fixed", "est")]) ||
      anyDuplicated(lambda[c("var1", "var2")]) || nrow(lambda) != 21L * 7L)
    results_error("Incomplete S7 loading matrix.")

  # 1.2 Exclude cross-loadings fixed to zero on the unstandardized scale
  cross <- lambda$fixed & lambda$est == 0
  main <- lambda[!cross, ]

  # 1.3 Check three loadings and one unit marker per factor
  # Only markers lack a standard error for the standardized loading.
  if (nrow(main) != 21L || anyDuplicated(main$var1) ||
      !all(table(main$var2) == 3L) ||
      !all(table(main$var2[main$fixed]) == 1L) || sum(main$fixed) != 7L ||
      !all(main$est[main$fixed] == 1) || !all(is.finite(main$std)) ||
      !identical(is.na(main$se_std), main$fixed) ||
      !all(is.finite(main$se_std[!main$fixed]) &
           main$se_std[!main$fixed] >= 0) ||
      !all(lambda$var1 %in% main$var1 & lambda$var2 %in% main$var2))
    results_error(
      "S7 loadings, marker constraints or standardized errors require review."
    )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Verify the sample and software reported in Table S7
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Read the sample size for the pruned model and the Step 00 version
  checks <- read.csv(files[["09.4"]])
  n <- checks$N[checks$model == "LNM_Pruned"]
  versions <- readLines(files[["00.3"]], warn = FALSE, encoding = "UTF-8")
  version <- sub(
    "^psychonetrics[[:space:]]+", "",
    grep("^psychonetrics[[:space:]]+", trimws(versions), value = TRUE)
  )

  # 2.2 Check the psychonetrics version before returning unrounded estimates
  if (length(n) != 1L || !is.finite(n) || n <= 0 || n != trunc(n) ||
      !identical(version, "0.17.8"))
    results_error("Review the sample size or psychonetrics version for S7.")
  list(loadings = main, n = n, version = version)
}
