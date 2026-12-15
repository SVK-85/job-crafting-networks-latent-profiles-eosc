#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┓ ┏┏┓┳┓┳┓  ┏┓┏┓┏┓┏┓┏┓                             #
#                            ┃┃┃┃┃┣┛┃┃  ┃┃┣┫┃┓┣ ┗┓                             #
#                            ┗┻┛┗┛┛╰┻┛  ┣┛┛┗┗┛┗┛┗┛                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             Print layout of the two editable Frontiers documents             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Select an exporter for the Word pagination test
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Validate the optional choice of Microsoft Word or LibreOffice
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L ||
    (length(args) && !args[[1L]] %in% c("word", "libreoffice", "auto"))) {
  stop("Rscript tests/word-pages.R [word|libreoffice|auto]")
}
engine <- if (length(args)) args[[1L]] else "auto"

# 1.2 Load the document checks and local export routines
source("R/frontiers.R", encoding = "UTF-8")
source("R/frontiers-check.R", encoding = "UTF-8")
source("tests/word-export.R", encoding = "UTF-8")
source("R/paper-word.R", encoding = "UTF-8")

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Check the manuscript and supplement using temporary PDF proofs
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Check labels and required notes on the last nine manuscript pages
paper_layout <- function(path) {
  pages <- pdftools::pdf_text(path)
  clean <- gsub("[[:space:]\u00a0-]", "", pages)
  header <- "JOBCRAFTINGNETWORKSANDLATENTPROFILES"
  clean <- gsub(header, "", clean, fixed = TRUE)
  clean <- sub("^[0-9]+", "", clean)
  displays <- tail(clean, 9L)
  labels <- c(paste0("Table", 1:4), paste0("Figure", 1:5))
  if (length(clean) < 12L || any(!nzchar(clean)) ||
      !all(startsWith(displays, labels)) ||
      !all(grepl("Note.", displays[-5L], fixed = TRUE))) {
    stop("Check the manuscript tables, figures and page breaks in Word.")
  }
  message("Verified ", length(clean), " paper pages with 9 display pages.")
  invisible(TRUE)
}

word_pages <- function() {
  # 2.2 Verify the two DOCX files before opening any temporary copies
  paper <- "_output/manuscript.docx"
  paper_verify_word(paper)
  path <- "_output/supplementary.docx"
  front_verify_word(path)

  # 2.3 Export paper and supplement outside the preprint directory
  temp <- tempfile("word-pagination-")
  if (!dir.create(temp, mode = "0700"))
    stop("Cannot create a temporary folder.")
  on.exit(unlink(temp, recursive = TRUE), add = TRUE)
  main <- file.path(temp, "paper.pdf")
  frontiers_pdf(paper, main, engine, check = paper_layout)
  proof <- file.path(temp, "pages.pdf")
  frontiers_pdf(path, proof, engine)

  # 2.4 Check the first author on each continuation page of the references
  pages <- gsub("[[:space:]\u00a0]+", "", pdftools::pdf_text(proof))
  pages <- sub("^[0-9]+", "", pages)
  if (!startsWith(pages[44L], "Epskamp,S.") ||
      !startsWith(pages[45L], "Robinaugh,D.")) {
    stop("Check the references on Word pages 44 and 45.")
  }
  message("PASS: Word layout verified on all 45 supplement pages.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. START | Verify both existing Word documents
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Inspect the existing output without downloading the results again
word_pages()
