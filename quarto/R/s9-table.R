#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┗┫   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗┛   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         S9 | Score distributions and internal consistency estimates          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format score distributions and reliability estimates for Table S9
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Match the Step 10 score identifiers to the approved row labels
s9_display <- function(data, editorial) {
  ids <- names(editorial$scores)
  if (anyDuplicated(ids) || !setequal(ids, data$scores$score))
    results_error("S9 labels do not match the archived score identifiers.")
  x <- data$scores[match(ids, data$scores$score), ]

  # 1.2 Omit leading zeros only for the alpha and omega coefficients
  decimal <- function(v) sub("^-", "−", sprintf("%.2f", v))
  coefficient <- function(v) sub("^(−?)0[.]", "\\1.", decimal(v))

  # 1.3 Report valid and missing counts separately for each score
  cells <- cbind(
    unlist(editorial$scores, use.names = FALSE),
    x$n_items, x$N_valid, x$N_missing, decimal(x$missing_percent),
    decimal(x$mean), decimal(x$sd), sprintf("%d–%d", x$min, x$max),
    decimal(x$skewness), decimal(x$kurtosis),
    coefficient(x$cronbach_alpha_raw), coefficient(x$mcdonald_omega_total)
  )
  colnames(cells) <- unlist(editorial$columns)
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE)
  )
}
