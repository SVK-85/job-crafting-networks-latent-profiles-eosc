#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┓ ┏┏┓┳┓┳┓  ┏┓┳┓ ┏┓                              #
#                              ┃┃┃┃┃┣┛┃┃  ┣ ┃┃ ┣                               #
#                              ┗┻┛┗┛┛╰┻┛  ┻ ┻┗┛┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Assembly of the Word document from the template and Quarto body        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Prepare a temporary copy of the Word template
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Load the functions used by the Quarto post-render hook
source("R/results.R", encoding = "UTF-8")
source("R/frontiers.R", encoding = "UTF-8")
source("R/frontiers-check.R", encoding = "UTF-8")
source("R/frontiers-references.R", encoding = "UTF-8")

# 1.2 Stage the candidate DOCX beside the target and clean up on exit
finish_word <- function(path) {
  target <- normalizePath(path, mustWork = TRUE)
  work <- tempfile("docx-")
  dir.create(work)
  staged <- tempfile("proof-", tmpdir = dirname(target), fileext = ".docx")
  on.exit(unlink(c(work, staged), recursive = TRUE), add = TRUE)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Combine the generated body with the Word template
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Keep the template settings and note separators together
  # Pandoc can omit the endnote part that the Word settings require.
  template <- file.path(front_dir, "frontiers.docx")
  utils::unzip(template, exdir = work)
  wd <- file.path(work, "word")
  links <- file.path(wd, "_rels", "document.xml.rels")
  rel <- xml2::read_xml(links)
  office <-
    "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
  # 2.2 Import only the document body and section properties from Pandoc
  utils::unzip(target, files = "word/document.xml", exdir = work,
               overwrite = TRUE)
  # 2.3 Match the footer ID if Pandoc renumbered its relationship
  doc_path <- file.path(wd, "document.xml")
  doc <- xml2::read_xml(doc_path)
  footer <- xml2::xml_find_all(doc, "//w:sectPr/w:footerReference")
  ids <- xml2::xml_children(rel)
  id <- xml2::xml_attr(ids, "Id")[
    xml2::xml_attr(ids, "Type") == paste0(office, "footer")
  ]
  stopifnot(length(footer) == 1L, length(id) == 1L, !is.na(id))
  ns <- xml2::xml_ns(doc)
  if (!identical(xml2::xml_attr(footer, "r:id", ns = ns), id)) {
    xml2::xml_set_attr(footer, "r:id", id, ns = ns)
    xml2::write_xml(doc, doc_path, options = "as_xml")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Attach the figures and bibliography links
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Copy the 17 verified PNGs and register their image relationships
  dir.create(file.path(wd, "media"), showWarnings = FALSE)
  for (i in 1:17) {
    media <- sprintf("media/S%02d.png", i)
    stopifnot(file.copy(front_figure_path(i), file.path(wd, media)))
    xml2::xml_add_child(rel, "Relationship", Id = paste0("axImage", i),
                        Type = paste0(office, "image"), Target = media)
  }

  # 3.2 Map each external link to its reference in publication order
  refs <- frontiers_references()
  for (i in seq_along(refs)) {
    xml2::xml_add_child(rel, "Relationship", Id = paste0("axLink", i),
                        Type = paste0(office, "hyperlink"),
                        TargetMode = "External",
                        Target = refs[[i]]$url)
  }
  xml2::write_xml(rel, links)
  # 3.3 Validate the assembled DOCX before replacing the generated file
  zip::zipr(staged, list.files(work, all.files = TRUE, no.. = TRUE),
            root = work, include_directories = FALSE, mode = "mirror")
  front_verify_word(staged)
  if (!file.rename(staged, target))
    stop("Close the previous Word file and try again.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Select the Word output from the Quarto render
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Read the output paths from the command line and Quarto
outputs <- commandArgs(trailingOnly = TRUE)
listed <- Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES")
if (nzchar(listed)) {
  # 4.2 Resolve a newline-separated list or the file containing it
  items <- strsplit(listed, "\n", fixed = TRUE)[[1L]]
  if (length(items) == 1L && !grepl("[.](docx|pdf)$", items) &&
      file.exists(items) && !dir.exists(items)) {
    items <- readLines(items, warn = FALSE, encoding = "UTF-8")
  }
  outputs <- c(outputs, items)
}

# 4.3 Run the packaging step only for the Word supplement
if (any(basename(trimws(outputs)) == "supplementary.docx")) {
  finish_word(file.path("_output", "supplementary.docx"))
}
