#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┓┏┓┳┳┓┏┓┏┓┳┓┏┓                                #
#                               ┃ ┃┃┃┃┃┃┃┣┫┣┛┣                                 #
#                               ┗┛┗┛┛ ┗┣┛┛┗┛╰┗┛                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Comparison of the Word supplement with its approved original         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Select the approved document and the PDF exporter
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the reference path and optional exporter from the command line
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L || length(args) > 2L) {
  stop("Rscript tests/compare.R path/to/approved.docx [libreoffice|word|auto]")
}
original <- normalizePath(path.expand(args[1]), mustWork = TRUE)
engine <- if (length(args) == 2L) args[2L] else "auto"

# 1.2 Load the Word checks and PDF export routines
source("R/frontiers.R", encoding = "UTF-8")
source("R/frontiers-check.R", encoding = "UTF-8")
source("tests/word-export.R", encoding = "UTF-8")

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Compare the generated Word file with the approved document
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
compare <- function() {
  # 2.1 Require a separate original and check its recorded SHA-256 digest
  test <- "_output/supplementary.docx"
  if (normalizePath(test) == original)
    stop("Supply the independent approval file.")
  if (digest::digest(file = original, algo = "sha256") !=
      front_read("approved.json")$approved_sha256) {
    warning(paste0(
      "The supplied Word file is not byte-identical to the signed-off ",
      "original. Checking its contents."
    ))
  }

  # 2.2 Verify the contents of both Word files before exporting them
  front_verify_word(original, generated = FALSE)
  front_verify_word(test)

  # 2.3 Use the same exporter for both proofs in a temporary directory
  work <- tempfile("compare-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  reference <- file.path(work, "approved.pdf")
  frontiers_pdf(original, reference, engine)
  candidate <- file.path(work, "candidate.pdf")
  frontiers_pdf(test, candidate, engine)

  # 2.4 Identify pages with differences in the extracted text
  a <- pdftools::pdf_text(reference)
  b <- pdftools::pdf_text(candidate)
  if (any(a != b))
    stop("PDF text differs on page(s): ", paste(which(a != b), collapse = ", "))

  # 2.5 Compare every pixel on each of the 45 pages at 144 dpi
  matches <- vapply(1:45, function(i) {
    p <- function(path) pdftools::pdf_render_page(path, page = i, dpi = 144)
    identical(p(reference), p(candidate))
  }, logical(1))
  if (!all(matches)) {
    stop("Visual difference on page(s): ",
         paste(which(!matches), collapse = ", "),
         ". Check both PDF engines, fonts and versions.")
  }
  message("PASS: 45/45 pages match at 144 dpi.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. START | Run the comparison
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Report the result for this pair of documents
compare()
