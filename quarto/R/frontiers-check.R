#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┓ ┏┏┓┳┓┳┓  ┏┓┓┏┏┓┏┓┓┏                             #
#                            ┃┃┃┃┃┣┛┃┃  ┃ ┣┫┣ ┃ ┣┫                             #
#                            ┗┻┛┗┛┛╰┻┛  ┗┛┛┗┗┛┗┛┛╰                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        Word package integrity, pagination controls and content checks        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Validate the internal structure of the Word package
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the note settings and content types from the DOCX
front_check_parts <- function(root, doc, targets) {
  word <- file.path(root, "word")
  settings <- xml2::read_xml(file.path(word, "settings.xml"))
  types <- xml2::read_xml(file.path(root, "[Content_Types].xml"))
  parts <- xml2::xml_children(types)
  office <-
    "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
  mime <- "application/vnd.openxmlformats-officedocument.wordprocessingml."
  attr_w <- function(x, key) {
    xml2::xml_attr(x, paste0("w:", key), ns = xml2::xml_ns(settings))
  }

  # 1.2 Verify each note part and its internal relationship
  for (kind in c("footnote", "endnote")) {
    tag <- paste0(kind, "s")
    file <- paste0(tag, ".xml")
    entry <- paste0("/word/", file)
    link <- targets[xml2::xml_attr(targets, "Type") == paste0(office, tag)]
    type <- xml2::xml_attr(parts, "ContentType")[
      which(xml2::xml_attr(parts, "PartName") == entry)
    ]
    if (!file.exists(file.path(word, file)) || length(link) != 1L ||
        !identical(xml2::xml_attr(link, "Target"), file) ||
        !is.na(xml2::xml_attr(link, "TargetMode")) &&
          xml2::xml_attr(link, "TargetMode") != "Internal" ||
        !identical(type, paste0(mime, tag, "+xml"))) {
      stop("Word package missing or incorrectly linked: ", entry)
    }

    # 1.3 Match separator IDs and roles to the Word settings
    # Missing separators can trigger a repair prompt when Word opens the file.
    query <- paste0("/w:settings/w:", kind, "Pr/w:", kind)
    required <- attr_w(xml2::xml_find_all(settings, query), "id")
    nodes <- xml2::xml_children(xml2::read_xml(file.path(word, file)))
    nodes <- nodes[xml2::xml_name(nodes) == kind]
    ids <- attr_w(nodes, "id")
    roles <- attr_w(nodes, "type")
    if (anyDuplicated(ids) || !setequal(required, c("-1", "0")) ||
        !all(required %in% ids) ||
        !identical(roles[match(c("-1", "0"), ids)],
                   c("separator", "continuationSeparator"))) {
      stop("Word separator definitions differ from settings: ", entry)
    }
  }

  # 1.4 Match the footer ID in the section properties to the packaged file
  link <- targets[xml2::xml_attr(targets, "Type") == paste0(office, "footer")]
  footer <- xml2::xml_find_all(doc, "//w:sectPr/w:footerReference")
  if (length(link) != 1L || length(footer) != 1L ||
      !identical(xml2::xml_attr(footer, "r:id", ns = xml2::xml_ns(doc)),
                 xml2::xml_attr(link, "Id")) ||
      !identical(xml2::xml_attr(link, "Target"), "footer1.xml") ||
      !file.exists(file.path(word, "footer1.xml"))) {
    stop("Missing or incorrectly linked Word footer.")
  }
  invisible(TRUE)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Inspect the completed document against the approved layout
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Unpack the DOCX into a temporary directory
front_verify_word <- function(path, generated = TRUE) {
  approved <- front_read("approved.json")
  tmp <- tempfile("validation-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)
  # 2.2 Require Times New Roman in the default paragraph style
  doc <- xml2::read_xml(file.path(tmp, "word/document.xml"))
  styles <- xml2::read_xml(file.path(tmp, "word/styles.xml"))
  base_font <- xml2::xml_find_first(styles, paste0(
    "//w:style[@w:type='paragraph' and @w:default='1']",
    "/w:rPr/w:rFonts[@w:ascii='Times New Roman' and @w:hAnsi='Times New Roman']"
  ))
  if (inherits(base_font, "xml_missing"))
    stop("Word base font must be Times New Roman.")
  # 2.3 Index relationship targets by unique ID
  rel <- xml2::read_xml(file.path(tmp, "word/_rels/document.xml.rels"))
  targets <- xml2::xml_children(rel)
  lookup <- setNames(
    xml2::xml_attr(targets, "Target"), xml2::xml_attr(targets, "Id")
  )
  stopifnot(!anyDuplicated(names(lookup)))
  if (generated) front_check_parts(tmp, doc, targets)
  # 2.4 Count document elements and flag edits, comments or a TOC field
  pick <- function(expr) xml2::xml_find_all(doc, expr)
  tables <- pick("//w:body/w:tbl")
  paragraphs <- pick("//w:body/w:p")
  drawings <- pick("//w:drawing//a:blip")
  urls <- pick("//w:hyperlink")
  stopifnot(length(tables) == 25L, length(paragraphs) == 121L,
            length(drawings) == 17L, length(urls) == 32L,
            length(pick("//w:tc")) == 3555L,
            length(pick("//w:tr")) == 524L,
            length(pick("//w:tr/w:trPr/w:cantSplit")) == 524L,
            length(pick("//w:del|//w:ins|//w:commentReference")) == 0L,
            !any(grepl("TOC", xml2::xml_text(pick("//w:instrText")))))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Check pagination controls before opening the document in Word
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Require both paragraph controls in all 3,555 table cells
  # Word determines the final page count using the installed fonts.
  if (generated) {
    on <- function(tag) {
      paste0(tag, "[not(@w:val='0' or @w:val='false' or @w:val='off')]")
    }
    cells <- "//w:body/w:tbl/w:tr/w:tc/w:p/w:pPr/"
    for (tag in c("w:keepNext", "w:keepLines")) {
      if (length(pick(paste0(cells, on(tag)))) != 3555L) {
        stop("The Word table pagination controls have changed.")
      }
    }

    # 3.2 Match page starts to tables, figures and bibliography entries
    idx <- xml2::xml_path(paragraphs)
    breaks <- pick(paste0("//w:body/w:p[w:pPr/", on("w:pageBreakBefore"), "]"))
    starts <- match(xml2::xml_path(breaks), idx)
    captions <- grep(
      "^Supplementary Table S[0-9]+[.]", xml2::xml_text(paragraphs)
    )
    plots <- match(xml2::xml_path(pick("//w:body/w:p[.//w:drawing]")), idx)
    refs <- which(xml2::xml_text(paragraphs) == "References")
    expected <- c(captions[-1L], plots, refs, refs + 11L, refs + 23L)
    # 3.3 Require 44 page starts and prevent splitting in all 524 rows
    if (length(starts) != 44L || !identical(starts, expected) ||
        length(pick("//w:body//w:br[@w:type='page']")) > 0L ||
        length(pick(paste0("//w:tr/w:trPr/", on("w:cantSplit")))) != 524L) {
      stop("Unexpected page starts or split-row settings in the Word document.")
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Verify the approved text and cell values
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Read each table in row order and restore line breaks in headings
  for (i in seq_along(tables)) {
    t <- tables[[i]]
    node <- xml2::xml_find_all(t, "./w:tr/w:tc")
    value <- xml2::xml_text(node)
    breaks <- xml2::xml_find_all(t, "./w:tr/w:tc[.//w:br]")
    if (length(breaks)) {
      indices <- match(xml2::xml_path(breaks), xml2::xml_path(node))
      value[indices] <- vapply(breaks, function(cell) {
        pieces <- xml2::xml_find_all(cell, ".//w:t|.//w:br")
        paste0(ifelse(xml2::xml_name(pieces) == "br", "\n",
                      xml2::xml_text(pieces)), collapse = "")
      }, "")
    }

    # 4.2 Check dimensions and the SHA-256 digest for each table
    if (length(node) != approved$table_cells[[i]] ||
        length(xml2::xml_find_all(t, "./w:tr")) != approved$table_rows[[i]] ||
        front_hash(value) != approved$table_sha256[[i]]) {
      stop("Word cell comparison failed at S", i)
    }
  }

  # 4.3 Identify changed paragraphs by their position in the document
  hashes <- vapply(
    xml2::xml_text(paragraphs), front_hash, "", USE.NAMES = FALSE
  )
  bad <- which(hashes != unlist(approved$paragraph_sha256, use.names = FALSE))
  if (length(bad))
    stop("Changed approved paragraph(s): ", paste(bad, collapse = ", "))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5. Resolve hyperlinks and verify embedded figures
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.1 Check every relationship ID before reading its target
  targets_for <- function(x, attr) {
    id <- xml2::xml_attr(x, attr, ns = xml2::xml_ns(doc))
    stopifnot(!anyNA(id), all(id %in% names(lookup)))
    unname(lookup[id])
  }

  # 5.2 Verify the sequence of reference URLs
  if (front_hash(targets_for(urls, "r:id")) != approved$links_sha256) {
    stop("Reference links or their order have changed.")
  }

  # 5.3 Select image hashes from the approved copy or the current build
  relative <- targets_for(drawings, "r:embed")
  expected_png <- if (!generated) {
    unlist(approved$reference_png_sha256, use.names = FALSE)
  } else if (nzchar(Sys.getenv("AXELF_BUILD_TMP"))) {
    unname(read_sums(file.path(front_run(), "png.sha256"))[paste0("F", 1:17)])
  } else {
    info <- jsonlite::read_json("_verification/build.json")
    unlist(info$png_sha256[paste0("F", 1:17)], use.names = FALSE)
  }

  # 5.4 Compare each embedded PNG with the expected SHA-256 digest
  if (length(expected_png) != 17L || anyNA(expected_png))
    stop("Missing image checksums.")
  for (i in seq_along(relative)) {
    hash <- digest::digest(
      file = file.path(tmp, "word", relative[i]), algo = "sha256"
    )
    if (!identical(hash, expected_png[[i]])) stop("Figure S", i, " differs.")
  }
  message(paste0(
    "Verified 25 tables, 3,555 cells, 121 paragraphs, ",
    "17 images and 32 linked references."
  ))
  invisible(TRUE)
}
