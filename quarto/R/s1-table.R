#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┓┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                               ┗┓┃   ┃ ┣┫┣┫┃ ┣                                #
#                               ┗┛┻   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S1 | Measurement model fit and residual covariances              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format fit indices and item pairs
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Show three decimals and omit the leading zero for fit indices
s1_decimal <- function(x) sub("^(-?)0[.]", "\\1.", sprintf("%.3f", x))

# 1.2 Join residual pairs in the order of the parameter export
s1_pair_text <- function(pairs) {
  labels <- paste(pairs$lhs, pairs$rhs, sep = "–")
  if (length(labels) <= 2L) return(paste(labels, collapse = " and "))
  paste(
    paste(head(labels, -1L), collapse = ", "), tail(labels, 1L), sep = ", and "
  )
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Assemble the measurement model comparison
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Match fit statistics to the approved model order
s1_display <- function(data, editorial) {
  ids <- names(editorial$models)
  if (anyDuplicated(ids) || !setequal(ids, rownames(data$fit)))
    results_error("S1 editorial labels do not match the archived models.")
  f <- data$fit[ids, ]

  # 2.2 Identify the sole scaled test with a p value of .001 or higher
  limit <- 10^(-3)
  exception <- which(f$pvalue.scaled >= limit)
  if (length(exception) != 1L)
    results_error("Review the S1 note before reporting scaled tests.")

  # 2.3 Fill the confidence level, sample size and model details
  fields <- list(
    confidence = sprintf("%g", 100 * unique(f$rmsea.ci.level)),
    n = sprintf("%d", unique(f$ntotal)),
    p_limit = s1_decimal(limit),
    exception = editorial$models[[ids[exception]]],
    exception_p = s1_decimal(f$pvalue.scaled[exception]),
    jcs_pairs = s1_pair_text(data$jcs),
    uwes_pairs = s1_pair_text(data$uwes)
  )
  fill <- function(text) {
    for (key in names(fields))
      text <- gsub(paste0("{", key, "}"), fields[[key]], text, fixed = TRUE)
    if (any(grepl("[{}]", text)))
      results_error("Unresolved field in S1 editorial text.")
    text
  }

  # 2.4 Place each robust RMSEA estimate beside its interval
  rmsea <- sprintf(
    "%s [%s, %s]", s1_decimal(f$rmsea.robust),
    s1_decimal(f$rmsea.ci.lower.robust), s1_decimal(f$rmsea.ci.upper.robust)
  )
  cells <- cbind(
    unname(unlist(editorial$models)),
    sprintf("%.2f", f$chisq.scaled), sprintf("%d", f$df.scaled),
    s1_decimal(f$cfi.robust), s1_decimal(f$tli.robust),
    rmsea, s1_decimal(f$srmr)
  )
  colnames(cells) <- fill(unlist(editorial$columns))
  list(
    title = editorial$title, cells = cells,
    note = fill(editorial$note), source = editorial$source
  )
}
