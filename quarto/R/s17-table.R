#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓━┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃ ┃   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻ ╹   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S17 | Pairwise demographic comparisons across the five profiles        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Report pairwise demographic tests in the original contrast order
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s17_display <- function(data, editorial) {
  # 1.1 Label each pair in the order used to calculate the age difference
  age <- data$age
  catg <- data$categorical
  profiles <- setNames(unname(unlist(editorial$profiles)), LETTERS[1:5])
  contrast <- paste(
    profiles[data$pairs[, 1]], profiles[data$pairs[, 2]], sep = " − "
  )
  decimal <- function(v)
    sub("^-", "−", sub("^-0[.]00$", "0.00", sprintf("%.2f", v)))
  probability <- function(v)
    ifelse(v < .001, "< .001", sub("^0[.]", ".", sprintf("%.3f", v)))

  # 1.2 Show pointwise intervals in years and omit df for the Wald z test
  ci <- sprintf(
    "[%s, %s]", decimal(age$CI95_lower_years_pointwise),
    decimal(age$CI95_upper_years_pointwise)
  )
  age_cells <- cbind(
    "Age", decimal(age$Difference_years), decimal(age$SE_difference_years),
    ci, decimal(age$Wald_z), "—", probability(age$p_value),
    probability(age$p_Holm)
  )

  # 1.3 Use dashes for estimates absent from joint Wald chi-square tests
  joint_cells <- cbind(
    as.character(catg$Variable), "—", "—", "—",
    decimal(catg$Wald_chisq), sprintf("%d", catg$df),
    probability(catg$p_value), probability(catg$p_Holm)
  )
  body <- rbind(age_cells, joint_cells)
  cells <- cbind(body[, 1], contrast, body[, -1])
  colnames(cells) <- unlist(editorial$columns)
  c(
    list(title = editorial$title, cells = cells),
    profile_note(editorial, data$counts)
  )
}
