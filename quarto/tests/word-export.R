#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┓ ┏┏┓┏┓┳┓┏┳┓                                #
#                                ┣  ╳ ┃┃┃┃┣┛ ┃                                 #
#                                ┗┛┛ ┗┣┛┗┛┛╰ ┻                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Temporary PDF proofs from Microsoft Word or LibreOffice            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the page sequence of the Word supplement
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
frontiers_check_pdf <- function(path) {
  # 1.1 Require a nonempty PDF with exactly 45 pages
  if (!file.exists(path) || !isTRUE(file.size(path) > 0)) {
    stop("No PDF was produced.", call. = FALSE)
  }
  n <- pdftools::pdf_info(path)$pages
  if (n != 45L) {
    stop("Expected 45 pages, found ", n,
         ". Check font availability and pagination.", call. = FALSE)
  }

  # 1.2 Remove spacing and leading page numbers before matching labels
  pages <- gsub("[[:space:]\u00a0]+", "", pdftools::pdf_text(path))
  pages <- sub("^[0-9]+", "", pages)

  # 1.3 Match tables on pages 1 to 25 and figures on pages 26 to 42
  labels <- c(paste0("SupplementaryTableS", 1:25, "."),
              paste0("SupplementaryFigureS", 1:17, "."),
              "References")
  labels[1L] <- paste0("SupplementaryMaterial", labels[1L])
  bad <- which(!startsWith(pages[1:43], labels))

  # 1.4 Flag missing notes, displaced labels and blank pages
  notes <- which(!grepl("Note.", pages[1:42], fixed = TRUE))
  blank <- which(nchar(pages) == 0L)
  bad <- sort(unique(c(bad, notes, blank)))
  if (length(bad)) {
    stop("Unexpected PDF content or page breaks on page(s) ",
         paste(bad, collapse = ", "), ".", call. = FALSE)
  }
  invisible(TRUE)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Set up the LibreOffice export
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Find an executable on the search path or in a macOS application
frontiers_soffice <- function() {
  paths <- c(
    unname(Sys.which(c("soffice", "libreoffice"))),
    "/Applications/LibreOffice.app/Contents/MacOS/soffice",
    path.expand("~/Applications/LibreOffice.app/Contents/MacOS/soffice")
  )
  paths <- paths[nzchar(paths) & file.access(paths, 1L) == 0L]
  if (length(paths)) paths[[1L]] else ""
}

# 2.2 Isolate the export from any open LibreOffice session
frontiers_lo_export <- function(executable, input, work) {
  profile <- file.path(work, "lo-profile")
  uri <- utils::URLencode(enc2utf8(profile), reserved = TRUE, repeated = TRUE)
  uri <- gsub("%2F", "/", uri, fixed = TRUE)
  if (.Platform$OS.type == "windows") uri <- paste0("/", sub("%3A", ":", uri))

  # 2.3 Preserve image resolution, document structure and bookmarks
  filter <- paste0(
    'pdf:writer_pdf_Export:{"UseLosslessCompression":',
    '{"type":"boolean","value":"true"},',
    '"ReduceImageResolution":{"type":"boolean","value":"false"},',
    '"UseTaggedPDF":{"type":"boolean","value":"true"},',
    '"ExportBookmarks":{"type":"boolean","value":"true"}}'
  )
  processx::run(
    executable,
    c(paste0("-env:UserInstallation=file://", uri), "--headless", "--norestore",
      "--convert-to", filter, "--outdir", work, input),
    timeout = 240, cleanup_tree = TRUE
  )
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Prepare the Microsoft Word export on macOS
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Pass Word the copy name and its destination in HFS path format
frontiers_word_export <- function(input, output, work) {
  script <- file.path(work, "export.applescript")
  writeLines(c(
    'on run argv',
    '  set docFile to (POSIX file (item 1 of argv)) as alias',
    '  set pdfName to (POSIX file (item 2 of argv)) as text',
    '  set copyName to item 3 of argv',
    '  with timeout of 180 seconds',
    '    tell application id "com.microsoft.Word"',
    '      if exists document copyName then error "Temporary name in use."',
    '      open docFile',
    '      if not (exists document copyName) then error "Copy not opened."',
    '      try',
    paste0(
      '        save as document copyName file name pdfName ',
      'file format format PDF'
    ),
    '      on error reasonText number reasonCode',
    '        try',
    '          close document copyName saving no',
    '        end try',
    '        error reasonText number reasonCode',
    '      end try',
    '      if exists document copyName then close document copyName saving no',
    '    end tell',
    '  end timeout',
    'end run'
  ), script)

  # 3.2 Run the AppleScript with a separate process timeout
  processx::run("/usr/bin/osascript", c(script, input, output, basename(input)),
                timeout = 240)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Export and check a copy of the document
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
frontiers_pdf <- function(docx, pdf, engine = "auto",
                          check = frontiers_check_pdf) {
  # 4.1 Validate the exporter and the input and output file extensions
  choices <- c("auto", "libreoffice", "word")
  if (length(engine) != 1L || !engine %in% choices) {
    stop("PDF engine must be auto, libreoffice, or word.", call. = FALSE)
  }
  if (!isTRUE(tolower(tools::file_ext(docx)) == "docx") ||
      !isTRUE(tolower(tools::file_ext(pdf)) == "pdf")) {
    stop("Expected a DOCX input and a PDF output.", call. = FALSE)
  }

  # 4.2 Prefer LibreOffice in automatic mode and restrict Word to macOS
  docx <- normalizePath(docx, mustWork = TRUE)
  lo <- frontiers_soffice()
  mac <- identical(Sys.info()[["sysname"]], "Darwin")
  if (engine == "auto") engine <- if (nzchar(lo)) "libreoffice" else "word"
  if ((engine == "libreoffice" && !nzchar(lo)) || (engine == "word" && !mac)) {
    stop(
      paste0("No compatible PDF exporter. Use LibreOffice, ",
             "or Microsoft Word on macOS."),
      call. = FALSE
    )
  }

  # 4.3 Stage a temporary DOCX on the destination file system
  dest <- normalizePath(dirname(pdf), winslash = "/", mustWork = TRUE)
  work <- tempfile("axelf-print-", tmpdir = dest)
  if (!dir.create(work, mode = "0700")) stop("Cannot stage PDF export.")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  input <- tempfile("axelf-", tmpdir = work, fileext = ".docx")
  if (!file.copy(docx, input)) stop("Cannot copy DOCX for PDF export.")
  output <- sub("[.]docx$", ".pdf", input)

  # 4.4 Use the selected application to produce the PDF proof
  message("Exporting PDF with ", engine, " ...")
  r <- if (engine == "libreoffice") {
    frontiers_lo_export(lo, input, work)
  } else {
    frontiers_word_export(input, output, work)
  }
  if (!file.exists(output)) {
    stop("PDF export failed. ", r$stdout, " ", r$stderr, call. = FALSE)
  }

  # 4.5 Check the pages before moving the proof to its destination
  check(output)
  if (!file.rename(output, pdf)) stop("Cannot publish the validated PDF.")
  message("Verified the temporary PDF proof for ", basename(docx), ".")
  invisible(pdf)
}
