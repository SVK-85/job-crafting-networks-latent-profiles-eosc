#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃┣┓   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗┛   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        S16 | Demographic estimates adjusted for classification error         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Display demographic estimates and one omnibus test per variable
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s16_display <- function(data, editorial) {
  # 1.1 Show Wald, df and Holm-adjusted p on the first row per variable
  x <- data$rows
  first <- !duplicated(x$Variable)
  p <- ifelse(
    x$p_Holm < .001, "< .001", sub("^0[.]", ".", sprintf("%.3f", x$p_Holm))
  )
  cells <- cbind(
    x$Category_label, as.matrix(x[LETTERS[1:5]]),
    ifelse(first, sprintf("%.2f", x$Wald), ""),
    ifelse(first, sprintf("%d", x$df), ""),
    ifelse(first, p, "")
  )

  # 1.2 Insert profile labels and retain each variable's valid sample size
  headings <- unlist(editorial$columns)
  colnames(cells) <- c(
    headings[1], unname(unlist(editorial$profiles)), headings[-1]
  )
  c(
    list(title = editorial$title, cells = cells),
    profile_note(editorial, data$counts)
  )
}
