#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┣┓   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗┛   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S6 | Confirmatory factor and latent network model fit             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Present the CFA and latent network model fit indices
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Order the models and flag the inadmissible M6 solution
s6_display <- function(data, editorial) {
  ids <- names(editorial$models)
  if (anyDuplicated(ids) || !setequal(ids, data$fit$model))
    results_error("S6 labels do not match the archived models.")
  f <- data$fit[match(ids, data$fit$model), ]
  labels <- unlist(editorial$models, use.names = FALSE)
  labels[!f$Admissible] <- paste0(labels[!f$Admissible], "^a^")

  # 1.2 Pair robust RMSEA estimates with their confidence limits
  decimal <- function(x) sub("^(-?)0[.]", "\\1.", sprintf("%.3f", x))
  rmsea <- sprintf(
    "%s [%s, %s]", decimal(f$rmsea.robust),
    decimal(f$rmsea.ci.lower.robust), decimal(f$rmsea.ci.upper.robust)
  )

  # 1.3 Format the fit statistics and information criteria by column
  cells <- cbind(
    labels, sprintf("%d", f$npar), sprintf("%.2f", f$chisq.scaled),
    sprintf("%d", f$df.scaled), decimal(f$cfi.robust), decimal(f$tli.robust),
    rmsea, decimal(f$srmr), sprintf("%.2f", f$AIC), sprintf("%.2f", f$BIC)
  )
  colnames(cells) <- unlist(editorial$columns)

  # 1.4 Insert the archived package version and the common sample size
  fill <- function(x) sub(
    "{version}", data$version,
    sub("{n}", unique(f$N), x, fixed = TRUE), fixed = TRUE
  )
  list(
    title = fill(editorial$title), cells = cells, note = fill(editorial$note),
    specific_note = editorial$specific_note
  )
}
