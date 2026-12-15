#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┏━  ┏┳┓┏┓┳┓┓ ┏┓                              #
#                              ┗┓┃┗┓   ┃ ┣┫┣┫┃ ┣                               #
#                              ┗┛┻┗┛   ┻ ┛┗┻┛┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                  S15 | Outcomes by modal profile assignment                  #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Locate the BCH comparison table in the publication inventory
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s15_bch_target <- function(catalog) {
  # 1.1 Resolve the original Word ID T16 to the current Table S14 label
  i <- which(vapply(
    catalog$components, function(e) identical(e$word_id, "T16"), logical(1)
  ))
  if (length(i) != 1L)
    results_error("Missing or ambiguous BCH comparisons table.")

  # 1.2 Check the title, both BCH exports and the destination anchor
  target <- catalog$components[[i]]
  if (!grepl("BCH-Adjusted Pairwise|Pairwise BCH-Adjusted", target$title) ||
      !all(c("14.Step12_LCPA_BCH_Final_Table.csv",
             "21.Step12_BCH_Pairwise_Comparisons.csv") %in%
           basename(unlist(target$paths))) ||
      !identical(target$label,
                 sub("^table-s", "Supplementary Table S", target$anchor)))
    results_error(
      "Check the BCH outcome-comparison destination before rendering S15."
    )
  c(list(index = i), target[c("word_id", "anchor", "label")])
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Display descriptive statistics by modal assignment
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
s15_display <- function(data, editorial, bch) {
  # 2.1 Align the two outcome labels and the five original profile labels
  x <- data$rows
  outcomes <- unlist(editorial$outcomes)
  profiles <- unlist(editorial$profiles)
  if (!identical(names(outcomes), unique(x$Outcome)) ||
      !identical(names(profiles), as.character(1:5)) || anyDuplicated(profiles))
    results_error(paste0(
      "S15 labels must correspond to both outcomes ",
      "and the five original profiles."
    ))

  # 2.2 Show both sample sizes alongside raw and standardized summaries
  decimal <- function(v)
    sub("^-", "−", sub("^-0[.]00$", "0.00", sprintf("%.2f", v)))
  cells <- cbind(
    ifelse(duplicated(x$Outcome), "", unname(outcomes[x$Outcome])),
    unname(profiles[as.character(x$Class)]),
    sprintf("%d", x$N_profile), sprintf("%d", x$N_valid),
    decimal(x$Mean_raw), decimal(x$SD_raw), decimal(x$Mean_z), decimal(x$SD_z)
  )
  colnames(cells) <- unlist(editorial$columns)

  # 2.3 Insert the Table S14 label and anchor in the two note forms
  note <- profile_note(editorial, data$counts)
  note$note <- sub("[-@sec-bch-{anchor}]", bch$label, note$note, fixed = TRUE)
  note$markdown <- sub("{anchor}", bch$anchor, note$markdown, fixed = TRUE)
  c(list(title = editorial$title, cells = cells), note)
}
