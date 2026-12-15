#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏━  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃┗┓  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                  S15 | Outcomes by modal profile assignment                  #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check outcome summaries by modal profile assignment
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
extract_s15 <- function(files) {
  # 1.1 Match both outcomes to the five profiles retained in Step 12
  counts <- read.csv(files[["12.2"]])
  counts <- counts[counts$Classes == 5L, ]
  x <- read.csv(files[["12.10"]], stringsAsFactors = FALSE)
  outcomes <- c("WAMI_total", "UWES3_total")
  measures <- c("N_profile", "N_valid", "Mean_raw", "SD_raw", "Mean_z", "SD_z")
  if (!all(c("Outcome", "Class", measures) %in% names(x)) || nrow(x) != 10L ||
      !all(x$Outcome %in% outcomes) || !all(x$Class %in% 1:5) ||
      anyDuplicated(x[c("Outcome", "Class")]) ||
      !all(is.finite(as.matrix(x[measures]))))
    results_error(
      "S15 requires ten distinct, complete outcome and profile records."
    )

  # 1.2 Check the counts against profile sizes and require nonnegative SDs
  x <- x[order(match(x$Outcome, outcomes), x$Class), ]
  if (any(x$N_profile != trunc(x$N_profile) | x$N_valid != trunc(x$N_valid) |
          x$N_valid < 2 | x$N_valid > x$N_profile |
          x$SD_raw < 0 | x$SD_z < 0) ||
      !identical(x$N_profile[1:5], x$N_profile[6:10]) ||
      !identical(counts$Class, 1:5) || !identical(counts$N, x$N_profile[1:5]))
    results_error(
      "Review S15 modal counts, outcome availability and standard deviations."
    )

  # 1.3 Sum profile sizes once and count valid scores by outcome
  total <- sum(x$N_profile[!duplicated(x$Class)])
  valid <- vapply(
    outcomes, function(id) sum(x$N_valid[x$Outcome == id]), numeric(1)
  )
  list(rows = x, counts = c(total = total, valid))
}
