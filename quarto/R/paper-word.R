#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┏┓┏┓┏┓┏┓┳┓  ┓ ┏┏┓┳┓┳┓                             #
#                            ┃┃┣┫┃┃┣ ┣┛  ┃┃┃┃┃┣┛┃┃                             #
#                            ┣┛┛┗┣┛┗┛┛╰  ┗┻┛┗┛┛╰┻┛                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Editable tables and the approved manuscript in Frontiers format        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Read the approval record and the physical Word table cells
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Keep the manuscript checks separate from the supplementary checks
paper_contract <- function() {
  jsonlite::read_json("editorial/paper/approved.json", simplifyVector = TRUE)
}

paper_digest <- function(file) {
  digest::digest(file = file, algo = "sha256", serialize = FALSE)
}

# 1.2 Join text runs in each cell without expanding merged headers
paper_cells <- function(doc) {
  tables <- xml2::xml_find_all(doc, "/w:document/w:body/w:tbl")
  lapply(tables, function(table) {
    rows <- xml2::xml_find_all(table, "./w:tr")
    lapply(rows, function(row) {
      cells <- xml2::xml_find_all(row, "./w:tc")
      vapply(cells, function(cell) {
        nodes <- xml2::xml_find_all(cell, ".//w:t")
        paste0(xml2::xml_text(nodes), collapse = "")
      }, "", USE.NAMES = FALSE)
    })
  })
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Populate the editable tables without changing the manuscript layout
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Calculate display values from the verified results
paper_fill_tables <- function(path, root, spec) {
  # Step 12 supplies all BCH means, SEs and pointwise intervals in Table 4.
  rows <- list(paper_t1(root), paper_t2(root), paper_t3(root), paper_t4(root))
  count <- vapply(rows, function(tab) sum(lengths(tab)), 0L)
  stopifnot(identical(count, spec$cell_counts))
  cells <- unlist(rows, use.names = FALSE)
  stopifnot(!anyNA(cells))

  # 2.2 Resolve each placeholder by cell number and optional character range
  # The source uses separate runs for raised stars and group letters. Keep
  # the original borders, breaks and run attributes exactly as supplied.
  xml <- rawToChar(readBin(path, "raw", n = file.size(path)))
  Encoding(xml) <- "UTF-8"
  pattern <- "[{][{]([0-9]+)(:([0-9]+)-([0-9]+))?[}][}]"
  hits <- gregexpr(pattern, xml, perl = TRUE)
  tags <- regmatches(xml, hits)[[1L]]
  stopifnot(length(tags) == spec$text_slots, !anyDuplicated(tags))
  fields <- regmatches(tags, regexec(pattern, tags, perl = TRUE))
  indices <- vapply(fields, function(x) as.integer(x[2L]), 0L)
  stopifnot(all(indices %in% seq_along(cells)))
  bins <- cut(unique(indices), c(0L, cumsum(count)), labels = FALSE)
  stopifnot(identical(tabulate(bins, nbins = 4L), spec$filled_cells))
  values <- vapply(seq_along(tags), function(i) {
    field <- fields[[i]]
    value <- cells[indices[i]]
    if (!nzchar(field[3L])) return(value)
    substr(value, as.integer(field[4L]), as.integer(field[5L]))
  }, "")
  if (any(grepl("[<>&]", values))) stop("Invalid numeric Word field.")
  regmatches(xml, hits) <- list(values)

  # 2.3 Check all cells, including static labels and intentional blanks
  writeBin(charToRaw(enc2utf8(xml)), path)
  actual <- paper_cells(xml2::read_xml(path))
  for (i in seq_along(rows)) {
    if (!identical(actual[[i]], rows[[i]])) {
      stop("Manuscript Table ", i, " differs from the verified cell values.")
    }
  }
  if (!identical(paper_digest(path), spec$parts[["word/document.xml"]])) {
    stop("The regenerated paper differs from the approved Word content.")
  }
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Verify every Word part against the approved file
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Check the archive inventory before unpacking it in a temporary directory
paper_verify_word <- function(path) {
  expected <- unlist(paper_contract()$parts)
  members <- utils::unzip(path, list = TRUE)$Name
  if (anyDuplicated(members) || !setequal(members, names(expected))) {
    stop("Unexpected manuscript Word package contents.")
  }
  work <- tempfile("paper-check-")
  if (!dir.create(work, mode = "0700")) stop("Cannot stage the Word check.")
  on.exit(unlink(work, recursive = TRUE))
  utils::unzip(path, exdir = work)

  # 3.2 Include text, hyperlinks, media, styles, headers and metadata
  for (name in names(expected)) {
    file <- file.path(work, name)
    if (!file.exists(file) ||
        !identical(paper_digest(file), expected[[name]])) {
      stop("Changed manuscript Word part: ", name)
    }
  }
  message("Verified all ", length(expected), " manuscript Word parts.")
  invisible(TRUE)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Assemble the manuscript from the template and verified sources
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Reject a different template or a different Step 09 path diagram
paper_word <- function(root, destination) {
  spec <- paper_contract()
  template <- "editorial/paper/template.docx"
  figure <- file.path(root, spec$figure2_file)
  media <- "word/media/image2.png"
  if (!identical(paper_digest(template), spec$template_sha256)) {
    stop("The manuscript template has changed.")
  }
  if (!identical(paper_digest(figure), spec$parts[[media]])) {
    stop("The Step 09 path diagram differs from the approved Figure 2.")
  }

  # 4.2 Keep the approved Word renditions of Figures 1 and 3 to 5
  work <- tempfile("paper-word-")
  if (!dir.create(work, mode = "0700")) stop("Cannot stage the paper.")
  stage <- tempfile("paper-", tmpdir = dirname(destination), fileext = ".docx")
  on.exit(unlink(c(work, stage), recursive = TRUE))
  utils::unzip(template, exdir = work)
  paper_fill_tables(file.path(work, "word/document.xml"), root, spec)
  if (!file.copy(figure, file.path(work, media), overwrite = TRUE)) {
    stop("Could not insert Figure 2 in the manuscript.")
  }

  # 4.3 Publish only after matching every decompressed part byte for byte
  zip::zipr(
    stage, names(spec$parts), root = work, mode = "mirror",
    include_directories = FALSE
  )
  paper_verify_word(stage)
  if (!file.rename(stage, destination)) {
    stop("Cannot save the Word manuscript. Close the previous file.")
  }
  invisible(TRUE)
}
