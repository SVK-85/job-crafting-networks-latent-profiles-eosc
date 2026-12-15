#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓━┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓ ┃   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛ ╹   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#   S7 | Loadings and marker constraints in the pruned latent network model    #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format standardized factor loadings for Table S7
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Group items by the approved factor order and sort by item identifier
s7_display <- function(data, editorial) {
  factors <- unlist(editorial$factors, use.names = FALSE)
  x <- data$loadings
  if (anyDuplicated(factors) || !setequal(factors, x$var2))
    results_error("S7 factor labels differ from the pruned model.")
  x <- x[order(match(x$var2, factors), x$var1), ]
  labels <- ifelse(duplicated(x$var2), "", x$var2)

  # 1.2 Mark reference items and use a dash for missing standard errors
  items <- paste0(x$var1, ifelse(x$fixed, "^a^", ""))
  loading <- sub("^(-?)0[.]", "\\1.", sprintf("%.2f", x$std))
  se <- ifelse(x$fixed, "—", sprintf("%.3f", x$se_std))
  cells <- cbind(labels, items, loading, se)
  colnames(cells) <- unlist(editorial$columns)

  # 1.3 Insert the sample size and psychonetrics version in the general note
  note <- sub("{n}", data$n, editorial$note, fixed = TRUE)
  list(
    title = editorial$title, cells = cells,
    note = sub("{version}", data$version, note, fixed = TRUE),
    specific_note = editorial$specific_note
  )
}
