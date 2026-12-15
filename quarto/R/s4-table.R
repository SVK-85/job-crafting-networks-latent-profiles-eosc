#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┃┃   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗╋   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S4 | Loadings for six job crafting measurement models             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Display standardized loadings for the six job crafting models
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Group indicators by their original M1 domain
s4_display <- function(data, editorial) {
  domains <- unlist(editorial$dimensions, use.names = FALSE)
  if (anyDuplicated(domains) || !setequal(domains, data$domains))
    results_error("S4 dimension labels do not match the retained domains.")
  index <- order(match(data$domains, domains), data$items)
  labels <- data$domains[index]
  labels <- ifelse(duplicated(labels), "", paste0("**", labels, "**"))

  # 1.2 Preserve the sign and display three decimals for each loading
  decimal <- function(x) sub(
    "^-", "−", sub("^(-?)0[.]", "\\1.", sprintf("%.3f", x))
  )
  values <- apply(data$loadings[index, ], 2L, decimal)

  # 1.3 Append the second-order block with values in the M5 column only
  higher <- matrix("—", nrow = length(domains), ncol = ncol(values),
                   dimnames = list(NULL, colnames(values)))
  higher[, "M5"] <- decimal(data$higher[domains])
  cells <- rbind(
    cbind(labels, data$items[index], values), cbind("", domains, higher)
  )
  colnames(cells) <- unlist(editorial$columns)
  list(
    title = editorial$title, cells = cells, item_count = length(index),
    second_order = editorial$second_order,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE)
  )
}
