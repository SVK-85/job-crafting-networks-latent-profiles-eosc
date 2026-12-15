#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃ ┫   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗┛   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S13 | Profile sizes and standardized indicator means             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Display profile sizes and standardized indicator means
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s13_display <- function(data, editorial) {
  # 1.1 Match the JCQ and JCS labels to the ordered indicator columns
  x <- data$profiles
  labels <- unlist(editorial$indicators)
  if (!identical(names(labels), colnames(data$means)))
    results_error("S13 indicator labels do not match the Step 12 columns.")

  # 1.2 Remove negative zero only after rounding means to two decimals
  values <- sprintf("%.2f", data$means)
  values[values == "-0.00"] <- "0.00"
  values <- matrix(sub("^-", "−", values), nrow = nrow(x))

  # 1.3 Print the number of profiles once per solution and mark retained rows
  cells <- cbind(
    ifelse(duplicated(x$Classes), "", sprintf("%d", x$Classes)),
    sprintf("%d", x$Class), sprintf("%d", x$N),
    sprintf("%.1f", 100 * x$Proportion), values
  )
  colnames(cells) <- c(unlist(editorial$columns), unname(labels))
  bold <- (x$Classes == editorial$retained_profiles) & cells != ""
  cells[bold] <- paste0("**", cells[bold], "**")
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE)
  )
}
