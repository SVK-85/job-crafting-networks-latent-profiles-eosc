#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃┃┫   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗┛   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S10 | Pearson correlations among the nine scale scores            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format zero-order correlations and confidence intervals for Table S10
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Enumerate the score pairs in the approved order and match by identifier
s10_display <- function(data, editorial) {
  labels <- unlist(editorial$scores)
  if (length(labels) != 9L || anyDuplicated(names(labels)) ||
      anyDuplicated(labels))
    results_error("S10 requires nine distinct score identifiers and labels.")
  keys <- utils::combn(names(labels), 2L)
  ids <- paste(keys[1L, ], keys[2L, ], sep = "-")
  if (!setequal(ids, data$pairs$pair))
    results_error("S10 score pairs differ from the Step 11 identifiers.")
  x <- data$pairs[match(ids, data$pairs$pair), ]

  # 1.2 Round correlations to two decimals and interval limits to three
  decimal <- function(v, digits) {
    text <- sprintf("%.*f", digits, v)
    sub("^-", "−", sub("^(-?)0[.]", "\\1.", text))
  }
  ci <- sprintf("[%s, %s]", decimal(x$lower, 3L), decimal(x$upper, 3L))
  p <- ifelse(x$p < .001, "< .001", decimal(x$p, 3L))
  cells <- cbind(
    unname(labels[keys[1L, ]]), unname(labels[keys[2L, ]]),
    sprintf("%d", x$n), decimal(x$r, 2L), ci, p
  )
  colnames(cells) <- unlist(editorial$columns)

  # 1.3 Insert the overall sample size and the range of pairwise counts
  note <- sub("{N}", data$total, editorial$note, fixed = TRUE)
  note <- sub("{n_min}", min(x$n), note, fixed = TRUE)
  note <- sub("{n_max}", max(x$n), note, fixed = TRUE)
  list(title = editorial$title, cells = cells, note = note)
}
