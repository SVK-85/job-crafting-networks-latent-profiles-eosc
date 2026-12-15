#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┳┓┏┓  ┏┓┓┏┏┓┏┓┓┏                              #
#                              ┃┃┃┃┣   ┃ ┣┫┣ ┃ ┣┫                              #
#                              ┣┛┻┛┻   ┗┛┛┗┗┛┗┛┛╰                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Preprint pagination, page content, embedded fonts and bookmarks        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Inspect the PDF structure and extract page text
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
preprint_check <- function(path, doc) {
  # 1.1 Require exactly 45 pages in the preprint
  if (!file.exists(path) || pdftools::pdf_info(path)$pages != 45L) {
    stop("Expected a 45-page preprint PDF.")
  }

  # 1.2 Check that Latin Modern Roman and Math are present and embedded
  fonts <- pdftools::pdf_fonts(path)
  names <- sub("^[A-Z]{6}[+]", "", fonts$name)
  if (!all(fonts$embedded) || !any(grepl("^LMRoman", names)) ||
      !any(grepl("^LatinModernMath", names)) ||
      !all(grepl("^(LMRoman|LatinModernMath)", names))) {
    stop("Unexpected or non-embedded PDF font: ", paste(names, collapse = ", "))
  }

  # 1.3 Match all 43 bookmark titles to the publication order
  headings <- c(paste0("Supplementary Table S", 1:25),
                paste0("Supplementary Figure S", 1:17), "References")
  marks <- pdftools::pdf_toc(path)$children
  if (!identical(vapply(marks, "[[", "", "title"), headings)) {
    stop("Unexpected table, figure or reference bookmarks.")
  }

  # 1.4 Normalize glyphs, spaces and ASCII hyphens but retain minus signs
  norm <- function(s) {
    s <- gsub("</?(sub|sup|b|i)>", "", paste0(s, collapse = ""), perl = TRUE)
    s <- chartr("𝛼𝛾𝜆𝜒𝜔¹²’", "αγλχω12'", s)
    gsub("[[:space:]\u00a0-]", "", s)
  }
  pages <- vapply(pdftools::pdf_text(path), norm, "", USE.NAMES = FALSE)
  chars <- function(x) sort(utf8ToInt(x))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Verify the 25 table pages against the approved content
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Assemble the expected heading, cells, notes and page number
  for (i in seq_along(doc$tables)) {
    t <- doc$tables[[i]]
    head <- norm(c(
      if (i == 1L) "Supplementary Material", headings[i], ".", t$title
    ))
    notes <- norm(c(t$notes, i))
    cells <- doc$values[[i]]
    header <- norm(cells[[1L]])
    body <- norm(unlist(cells[-1L], use.names = FALSE))
    actual <- pages[i]

    # 2.2 Compare sorted characters to allow for reordered header lines
    if (!startsWith(actual, head) ||
        !identical(chars(actual), chars(paste0(head, header, body, notes)))) {
      stop("PDF caption or content differs at Table S", i)
    }

    # 2.3 Isolate the body and allow for raised marks in Tables S5 to S7
    middle <- substr(actual, nchar(head) + nchar(header) + 1L,
                     nchar(actual) - nchar(notes))
    strip <- function(x) {
      if (i == 5L) x <- gsub("*", "", x, fixed = TRUE)
      if (i %in% c(6L, 7L)) x <- gsub("a", "", x, fixed = TRUE)
      x
    }

    # 2.4 Check the order of cells and the placement of notes
    if (!identical(strip(middle), strip(body)) ||
        !endsWith(strip(actual), strip(notes))) {
      stop("PDF cell order, values or notes differ at Table S", i)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Check the 17 figures and their legends
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Compare each caption and note with its source text
  for (i in seq_along(doc$figures)) {
    j <- 25L + i
    item <- doc$figures[[i]]
    if (pages[j] != norm(c(headings[j], ".", item$title, item$note, j))) {
      stop("PDF caption or note differs at Figure S", i)
    }

    # 3.2 Check the upper part of each page for visible plot content
    img <- pdftools::pdf_render_page(path, page = j, dpi = 36)
    area <- img[1:3, , 32:130]
    if (sum(as.integer(area) < 225L) < 40L) stop("Missing plot at Figure S", i)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Verify how the 32 references span the last three pages
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Assign complete records to pages 43, 44 and 45
  references <- vapply(doc$refs, front_ref_text, "")
  groups <- list(1:10, 11:21, 22:32)

  # 4.2 Check the page number, heading and sequence of references
  for (i in 43:45) {
    if (!endsWith(pages[i], as.character(i)))
      stop("Unexpected footer on page ", i)
    expected <- norm(c(
      if (i == 43L) "References", references[groups[[i - 42L]]], i
    ))
    if (pages[i] != expected) stop("PDF reference layout differs on page ", i)
  }

  # 4.3 Report completion only after all pages pass
  message("Verified 45 pages, 25 complete tables, 17 figure pages, ",
          "32 references and embedded Latin Modern fonts.")
  invisible(TRUE)
}
