#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┏┓┏┓┏┓┏┓┳┓  ┏┓┓┏┏┓┏┓┓┏                            #
#                            ┃┃┣┫┃┃┣ ┣┛  ┃ ┣┫┣ ┃ ┣┫                            #
#                            ┣┛┛┗┣┛┗┛┛╰  ┗┛┛┗┗┛┗┛┛╰                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Public plot fingerprints, page sequence and table citations          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the manuscript sources before retrieving the results
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Bind the four public plots to the revised manuscript contract
paper_figures <- function() {
  file <- "inventory/paper-figures.sha256"
  plots <- "edce6b6e2d1897e94bb9d485fded56e794945032debe653253fdba8a7e23d49e"
  paper <- "db3fadfc926df5eb9c08dde899963c6b80d2ed0e1d9333e45223130385c08994"
  stopifnot(
    identical(paper_digest(file), plots),
    identical(paper_digest("editorial/paper/approved.json"), paper)
  )
  hashes <- read_sums(file)
  stopifnot(length(hashes) == 4L)
  hashes
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Verify the paper preprint
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Check the opening pages, references and complete display blocks
paper_verify_pdf <- function(path) {
  pages <- pdftools::pdf_text(path)
  compact <- gsub("[[:space:]\u00a0-]", "", pages)
  labels <- c(paste0("Table", 1:4), paste0("Figure", 1:5))
  if (length(pages) < 12L || any(nchar(compact) < 20L) ||
      !startsWith(compact[1L], "PsychometricNetworksandLatentProfiles") ||
      !startsWith(compact[2L], "Abstract") ||
      !any(startsWith(compact, "References")) ||
      !all(startsWith(tail(compact, 9L), labels))) {
    stop("Check the manuscript pages, headings and display order.")
  }

  # 2.2 Verify every supplementary table citation, including paired citations
  text <- paste0(compact, collapse = "")
  pattern <- "SupplementaryTables?S[0-9]+(andS[0-9]+)?"
  found <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]]
  expected <- paper_contract()$supplementary_table_callouts
  if (!identical(found, gsub(" ", "", expected, fixed = TRUE))) {
    stop("The PDF supplementary table citations differ from the manuscript.")
  }

  # 2.3 Require embedded Latin Modern text and mathematics
  fonts <- pdftools::pdf_fonts(path)
  stopifnot(
    all(fonts$embedded), any(grepl("LMRoman", fonts$name)),
    any(grepl("LatinModernMath", fonts$name))
  )
  message(
    "Verified ", length(pages), " manuscript pages, 4 tables, 5 figures, ",
    length(found), " supplementary citations and embedded fonts."
  )
  invisible(TRUE)
}
