#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┓┳┓┏┓┏┓┳┓ ┏┓┏┓                                #
#                               ┃┃┣┛┃┃┣ ┃┃ ┣ ┗┓                                #
#                               ┣┛┛╰┗┛┻ ┻┗┛┗┛┗┛                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Profile labels and column headings for Tables S15 to S17           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Match the reporting labels to the five retained profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
profile_wording <- function(path) {
  # 1.1 Use the same profile names in Tables S15 through S17
  wording <- yaml::read_yaml(path, eval.expr = FALSE)
  wording$profiles <- yaml::read_yaml(
    "editorial/profile-labels.yml", eval.expr = FALSE
  )

  # 1.2 Require one distinct label per profile in the original order
  if (!identical(names(wording$profiles), as.character(1:5)) ||
      anyDuplicated(wording$profiles))
    results_error("Expected one label per original five-profile class.")
  wording
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Prepare plain text and Markdown versions of the table notes
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
profile_note <- function(wording, counts) {
  # 2.1 Replace each citation only in the Markdown version
  markdown <- wording$note
  for (key in names(wording$citations)) {
    if (!grepl(key, markdown, fixed = TRUE))
      results_error("Unmatched citation in ", wording$title)
    markdown <- sub(key, wording$citations[[key]], markdown, fixed = TRUE)
  }

  # 2.2 Insert the same sample sizes into both versions
  texts <- c(note = wording$note, markdown = markdown)
  for (name in names(counts))
    texts <- gsub(
      paste0("{", name, "}"), sprintf("%d", counts[[name]]), texts,
      fixed = TRUE
    )
  as.list(texts)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Wrap column headings for the two profile summaries
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
profile_print_headings <- function(cells, id) {
  h <- colnames(cells)
  if (id == "s15") {
    # 3.1 Separate the score metric from the statistic in Table S15
    h[3:8] <- sub(" ", "\n", h[3:8], fixed = TRUE)
  } else {
    # 3.2 Preserve the hyphen in Approach-oriented in Table S16
    h[2:6] <- gsub(
      " ", "\n", sub("Approach-", "Approach-\n", h[2:6], fixed = TRUE),
      fixed = TRUE
    )
    h[c(7, 9)] <- sub(" ", "\n", h[c(7, 9)], fixed = TRUE)
  }
  h
}
