#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃ ┫  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S13 | Profile sizes and standardized indicator means             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check profile sizes and indicator means across solutions
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
extract_s13 <- function(files) {
  # 1.1 Identify each profile by both solution size and class number
  counts <- read.csv(files[["12.2"]], stringsAsFactors = FALSE)
  means <- read.csv(files[["12.3"]], stringsAsFactors = FALSE)
  key <- c("Classes", "Class")
  size_fields <- c(key, "N", "Proportion")
  mean_fields <- c(key, "Parameter", "Mean_z")
  if (!all(size_fields %in% names(counts)) ||
      !all(c("Model", mean_fields) %in% names(means)))
    results_error(
      "S13 requires profile sizes and standardized model estimates."
    )

  # 1.2 Use the same 27 profiles and ordering as Table S12
  counts <- counts[counts$Classes %in% 2:7, size_fields]
  means <- means[means$Model == 1 & means$Classes %in% 2:7, mean_fields]
  indicators <- c(
    "JCQ_TC", "JCQ_CC", "JCQ_RC", "JCS_ISJR", "JCS_DHJD", "JCS_ISOJR",
    "JCS_ICJD"
  )
  if (anyNA(counts) || anyDuplicated(counts[key]) ||
      !identical(counts$Classes, rep(2:7, 2:7)) ||
      !identical(counts$Class, sequence(2:7)) ||
      any(counts$N < 0 | counts$N != trunc(counts$N)))
    results_error(
      "S13 requires 27 unique original profile identifiers in S12 order."
    )

  # 1.3 Reconcile modal proportions with the common sample size
  totals <- unique(as.numeric(tapply(counts$N, counts$Classes, sum)))
  if (length(totals) != 1L || !is.finite(totals) || totals <= 0 ||
      any(abs(tapply(counts$Proportion, counts$Classes, sum) - 1) > 1e-12) ||
      any(abs(counts$Proportion - counts$N / totals) > 1e-12))
    results_error(
      "S13 profile counts or proportions disagree within solutions."
    )

  # 1.4 Require a finite standardized mean for each job crafting indicator
  if (nrow(means) != nrow(counts) * length(indicators) || anyNA(means) ||
      any(!is.finite(means$Mean_z)) || !setequal(means$Parameter, indicators) ||
      anyDuplicated(means[c(key, "Parameter")]))
    results_error("Missing, duplicated or invalid S13 indicator estimates.")

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Align model estimates with modal profile counts
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Retain unmatched records on either side so the check can detect them
  wide <- reshape(means, idvar = key, timevar = "Parameter", direction = "wide")
  names(wide) <- sub("^Mean_z[.]", "", names(wide))
  counts$position <- seq_len(nrow(counts))
  joined <- merge(counts, wide, by = key, all = TRUE, sort = FALSE)
  if (nrow(joined) != nrow(counts) || anyNA(joined) ||
      anyDuplicated(joined[key]))
    results_error(
      "S13 requires exactly seven estimates for every Classes and Class pair."
    )

  # 2.2 Restore the count file order before selecting indicator columns
  joined <- joined[order(joined$position), ]
  list(
    profiles = joined[size_fields], means = as.matrix(joined[indicators]),
    n = totals
  )
}
