#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃┏┛   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗━   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#    S12 | Average posterior probabilities and classification probabilities    #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format profile sizes and classification probabilities for Table S12
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Check the sample size and unique BIC minimum against the approved table
s12_display <- function(data, editorial) {
  x <- data$profiles
  if (data$n != editorial$approved_n || length(data$bic_min) != 1L ||
      data$bic_min != editorial$retained_profiles)
    results_error(
      "Review S12 sample size or retained solution against the approved note."
    )

  # 1.2 Print K once per solution and keep APP and CP in separate columns
  first <- !duplicated(x$Classes)
  probability <- function(v) sub("^0[.]", ".", sprintf("%.2f", v))
  cells <- cbind(
    ifelse(first, sprintf("%d", x$Classes), ""), sprintf("%d", x$Class),
    sprintf("%d", x$N), sprintf("%.1f", 100 * x$Proportion),
    probability(x$APP), probability(x$CP)
  )
  colnames(cells) <- unlist(editorial$columns)

  # 1.3 Highlight only nonempty cells of the retained solution
  bold <- (x$Classes == editorial$retained_profiles) & cells != ""
  cells[bold] <- paste0("**", cells[bold], "**")
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE)
  )
}
