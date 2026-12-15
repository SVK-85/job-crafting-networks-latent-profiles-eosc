#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┳┓┏┓┏┓┏┓┳┓┏┓┓ ┏┏┓┏┓┏┓                             #
#                            ┣┛┣ ┣ ┣ ┣┛┣ ┃╲┃┃ ┣ ┗┓                             #
#                            ┛╰┗┛┻ ┗┛┛╰┗┛┛ ┗┗┛┗┛┗┛                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Bibliographic entries and links in the approved reference order        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Import the bibliography in the approved order
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Require 32 distinct keys in the editorial record
frontiers_references <- function(file = "references.bib") {
  path <- normalizePath(file, mustWork = TRUE)
  rules <- yaml::read_yaml(
    "editorial/frontiers/references.yml", eval.expr = FALSE
  )
  order <- unlist(rules$order, use.names = FALSE)
  if (length(order) != 32L || anyDuplicated(order)) {
    stop("Expected 32 distinct keys in the approved bibliography order.")
  }

  # 1.2 Convert BibTeX to CSL JSON with the Pandoc bundled with Quarto
  cli <- Sys.which("quarto")
  if (!nzchar(cli)) stop("Quarto CLI not found for BibTeX conversion.")
  output <- processx::run(
    cli, c("pandoc", "-f", "bibtex", "-t", "csljson", path),
    encoding = "UTF-8"
  )
  entries <- jsonlite::fromJSON(output$stdout, simplifyVector = FALSE)
  # 1.3 Identify missing, extra or repeated bibliography keys
  ids <- vapply(entries, `[[`, "", "id")
  if (anyDuplicated(ids) || !setequal(ids, order)) {
    stop("Check bibliography keys. Missing: ",
         paste(setdiff(order, ids), collapse = ", "), ". Extra or repeated: ",
         paste(unique(c(setdiff(ids, order), ids[duplicated(ids)])),
               collapse = ", "))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Format author names and publication years
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Report invalid fields with their BibTeX key
  format_entry <- function(entry) {
    fail <- function(...) stop(entry$id, ": ", ..., call. = FALSE)
    field <- function(x, label) {
      if (!is.character(x) || length(x) != 1L ||
          is.na(x) || !nzchar(trimws(x))) {
        fail("Missing or invalid ", label, ".")
      }
      x
    }

    # 2.2 Retain surname particles and form initials from given names
    author <- function(person) {
      family <- field(person$family, "author surname")
      given <- field(person$given, "author given name")
      surname <- paste(
        c(person[["non-dropping-particle"]], family), collapse = " "
      )
      words <- strsplit(trimws(given), "[[:space:]]+")[[1L]]
      initials <- paste0(substr(words, 1L, 1L), ".", collapse = " ")
      paste(surname, initials, sep = ", ")
    }

    # 2.3 List the first six authors before et al. for longer bylines
    if (!length(entry$author)) fail("No authors.")
    names <- vapply(entry$author, author, "")
    count <- length(names)
    authors <- if (count > 6L) {
      paste(c(names[1:6], "et al."), collapse = ", ")
    } else if (count > 1L) {
      paste(paste(names[-count], collapse = ", "), names[count], sep = ", and ")
    } else {
      names[[1L]]
    }

    # 2.4 Require a single four-digit year for each entry
    year <- unlist(entry$issued[["date-parts"]], use.names = FALSE)
    if (length(year) != 1L || !grepl("^[0-9]{4}$", year))
      fail("Expected a year.")
    before <- sprintf("%s (%s). ", authors, year)

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 3. Build the reference text and resolve its link
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    # 3.1 Select the abbreviated journal title or the book title for italics
    title <- field(entry$title, "title")
    if (identical(entry$type, "article-journal")) {
      journal <- field(entry[["container-title"]], "journal")
      italic <- field(
        rules$journals[[journal]], paste("abbreviation for", journal)
      )
      volume <- field(as.character(entry$volume), "volume")
      page <- field(entry$page, "pages or article number")
      # 3.2 Distinguish article identifiers from page ranges
      locator <- if (grepl("^Article [a-zA-Z]?[0-9]+$", page)) {
        sub("^Article ", ":", page)
      } else if (grepl("^[0-9]+[-–][0-9]+$", page)) {
        paste0(", ", sub("-", "–", page, fixed = TRUE))
      } else {
        fail("Unknown page or article locator: ", page)
      }
      ending <- if (grepl("[.!?]$", title)) " " else ". "
      before <- paste0(before, title, ending)
      after <- paste0(" ", volume, locator)
    } else if (identical(entry$type, "book")) {
      italic <- title
      after <- ""
    } else {
      fail("Unsupported publication type: ", entry$type)
    }

    # 3.3 Use the DOI when available and require HTTPS for other links
    if (!is.null(entry$DOI)) {
      label <- field(entry$DOI, "DOI")
      if (!grepl("^10[.][0-9]{4,9}/[^[:space:]]+$", label)) fail("Invalid DOI.")
      url <- paste0("https://doi.org/", label)
      after <- paste0(after, ". doi: ")
    } else {
      url <- label <- field(entry$URL, "URL")
      if (!grepl("^https://[^[:space:]]+$", url)) fail("Invalid URL.")
      after <- paste0(after, ". Available online at: ")
    }
    list(key = entry$id, before = before, italic = italic, after = after,
         label = label, url = url)
  }

  # 3.4 Return the ordered entries after checking for duplicate links
  result <- lapply(entries[match(order, ids)], format_entry)
  if (anyDuplicated(vapply(result, `[[`, "", "url"))) {
    stop("Repeated bibliographic URL or DOI.")
  }
  result
}
