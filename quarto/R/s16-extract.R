#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃┣┓  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        S16 | Demographic estimates adjusted for classification error         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check adjusted demographic estimates and omnibus tests
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
extract_s16 <- function(files) {
  # 1.1 Preserve the age and percentage precision of Step 12 export 16
  profiles <- LETTERS[1:5]
  x <- read.csv(
    files[["12.16"]], colClasses = setNames(rep("character", 5L), profiles),
    stringsAsFactors = FALSE
  )
  labels <- c(
    "Mean age (years)", "Male", "Female", "Non-university education",
    "University degree", "Postgraduate"
  )
  variables <- c("Age", "Gender", "Education")
  fields <- c("N_valid", "Wald", "df", "p_Holm")
  if (!all(c("Variable", "Category_label", profiles, fields) %in% names(x)) ||
      nrow(x) != length(labels) || !setequal(x$Category_label, labels) ||
      anyNA(x))
    results_error("Missing or duplicated S16 demographic categories or fields.")

  # 1.2 Verify the formats of age means and category percentages
  x <- x[match(labels, x$Category_label), ]
  if (!identical(x$Variable, rep(variables, 1:3)) ||
      !all(grepl("^[0-9]+[.][0-9]{2}$", unlist(x[1L, profiles]))) ||
      !all(grepl("^[0-9]+[.][0-9]%$", unlist(x[-1L, profiles]))) ||
      !all(is.finite(as.matrix(x[fields]))) ||
      any(x$N_valid <= 0 | x$N_valid != trunc(x$N_valid)) ||
      any(x$Wald < 0 | x$df <= 0 | x$df != trunc(x$df) |
          x$p_Holm < 0 | x$p_Holm > 1))
    results_error(
      "Review the archived S16 profile cells, counts and omnibus tests."
    )

  # 1.3 Confirm that all categories of a variable share one omnibus test
  omnibus <- unique(x[c("Variable", fields)])
  if (nrow(omnibus) != length(variables))
    results_error(
      "Inconsistent S16 omnibus results within a demographic variable."
    )
  list(rows = x, counts = setNames(omnibus$N_valid, omnibus$Variable))
}
