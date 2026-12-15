#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃┃┃   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗╋   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#     S14 | Pairwise BCH contrasts for meaningful work and work engagement     #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Report pairwise BCH contrasts for meaningful work and engagement
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s14_display <- function(data, editorial) {
  # 1.1 Align the profile labels with the archived contrast directions
  x <- data$pairs
  outcomes <- unlist(editorial$outcomes)
  profiles <- unlist(editorial$profiles)
  if (!identical(names(profiles), LETTERS[1:5]) || anyDuplicated(profiles) ||
      !identical(names(outcomes), unique(x$outcome)))
    results_error(
      "S14 labels must follow the archived profile and approved outcome order."
    )

  # 1.2 Display pointwise confidence limits beside each mean difference
  decimal <- function(v)
    sub("^-", "−", sub("^-0[.]00$", "0.00", sprintf("%.2f", v)))
  probability <- function(v)
    ifelse(v < .001, "< .001", sub("^0[.]", ".", sprintf("%.3f", v)))
  contrast <- paste(profiles[x$first], profiles[x$second], sep = " − ")
  ci <- sprintf("[%s, %s]", decimal(x$lower), decimal(x$upper))

  # 1.3 Keep the unadjusted and Holm-adjusted p values in separate columns
  cells <- cbind(
    ifelse(duplicated(x$outcome), "", unname(outcomes[x$outcome])), contrast,
    decimal(x$difference), decimal(x$se), ci, decimal(x$z),
    probability(x$p), probability(x$holm)
  )
  colnames(cells) <- unlist(editorial$columns)
  note <- editorial$note
  for (id in names(outcomes))
    note <- sub(paste0("{", id, "}"), data$n[[id]], note, fixed = TRUE)
  list(title = editorial$title, cells = cells, note = note)
}
