#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓┏┓┏┓┳┓  ┏┓┳┓┏┓                              #
#                              ┃┃┣┫┃┃┣ ┣┛  ┃┃┃┃┣                               #
#                              ┣┛┛┗┣┛┗┛┛╰  ┣┛┻┛┻                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        Manuscript text, citations, tables and figures in Latin Modern        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Interpret the manuscript's inline typography
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read a qualified attribute, retaining empty defaults for absent styles
paper_attr <- function(x, tag, default = "") {
  value <- xml2::xml_attr(x, tag, ns = xml2::xml_ns(x))
  if (length(value) == 1L && !is.na(value)) value else default
}

# 1.2 Preserve statistical signs in the Latin Modern math font
paper_escape <- function(s) {
  x <- preprint_inline(s)
  tokens <- c("≤" = "\\(\\leq\\)", "≥" = "\\(\\geq\\)", "−" = "\\(-\\)")
  for (key in names(tokens)) {
    x <- gsub(key, tokens[[key]], x, fixed = TRUE)
  }
  gsub("\u00a0", "~", x, fixed = TRUE)
}

# 1.3 Respect the sequence of text and breaks inside each Word run
paper_inline <- function(urls) {
  one <- xml2::xml_find_first
  all <- xml2::xml_find_all
  run <- function(node, br) {
    parts <- all(node, "./w:t|./w:br")
    value <- front_join(parts, function(p) {
      if (xml2::xml_name(p) == "t") return(paper_escape(xml2::xml_text(p)))
      if (paper_attr(p, "w:type") == "page") "" else br
    })
    if (!nzchar(value)) return("")
    props <- one(node, "./w:rPr")
    if (inherits(props, "xml_missing")) return(value)
    property <- function(k) {
      x <- one(props, paste0("./w:", k))
      if (inherits(x, "xml_missing")) return("")
      paper_attr(x, "w:val", "on")
    }
    active <- function(k) !property(k) %in% c("", "0", "false", "off")
    if (active("i")) value <- paste0("\\textit{", value, "}")
    if (active("b") || property("rStyle") == "AbstractLabel") {
      value <- paste0("\\textbf{", value, "}")
    }
    vertical <- property("vertAlign")
    if (vertical %in% c("subscript", "superscript")) {
      value <- paste0("\\text", vertical, "{", value, "}")
    }
    value
  }

  # 1.4 Keep the link label and destination distinct for DOI and email links
  function(node, br = " ") {
    elements <- all(node, "./w:r|./w:hyperlink|./w:fldSimple/w:r")
    front_join(elements, function(el) {
      if (xml2::xml_name(el) != "hyperlink") return(run(el, br))
      url <- urls[[paper_attr(el, "r:id")]]
      if (!grepl("^(https://|mailto:)[-A-Za-z0-9._:/()@]+$", url)) {
        stop("Unexpected link scheme or characters in the approved Word file.")
      }
      label <- xml2::xml_text(el)
      # Add zero-width break opportunities at URL punctuation.
      tokens <- strsplit(label, "", fixed = TRUE)[[1L]]
      visible <- front_join(tokens, function(s) {
        after <- if (s %in% c("/", "-", ".", "_")) "\\allowbreak{}" else ""
        paste0(paper_escape(s), after)
      })
      paste0("\\href{", url, "}{", visible, "}")
    })
  }
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Compose the title page, abstract and main text
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Preserve the title, author order and the complete author note
paper_cover <- function(p, inline) {
  text <- function(i) inline(p[[i]])
  raw <- paper_escape(xml2::xml_text(p[[1L]]))
  title <- strsplit(raw, ": ", fixed = TRUE)[[1L]]
  stopifnot(length(title) == 2L)
  title[1L] <- sub(" and Latent ", " and\\\\\nLatent ", title[1L], fixed = TRUE)
  subtitle <- sub(" Using the ", "\\\\\nUsing the ", title[2L], fixed = TRUE)
  heading <- function(i) paste0("\\CoverLabel{", text(i), "}")
  c(
    "\\pdfbookmark[0]{Title page}{paper-title}",
    "\\begin{center}\\vspace*{5mm}",
    "{\\fontsize{20}{24}\\selectfont\\bfseries",
    paste0(title[1L], ":\\par}\\vspace{4mm}"),
    "{\\fontsize{15}{19}\\selectfont",
    paste0(subtitle, "\\par}\\vspace{9mm}"),
    paste0("{\\Large ", text(2L), "\\par}\\vspace{4mm}"),
    "\\begin{minipage}{.94\\linewidth}\\centering\\small",
    paste0(text(3L), "\\par\\vspace{1.5mm}"),
    text(4L), "\\end{minipage}\\end{center}\\vfill",
    "\\noindent{\\color{RuleBlue}\\rule{\\linewidth}{.45pt}}\\par",
    "\\begingroup\\fontsize{10.5}{14}\\selectfont\\raggedright",
    heading(5L), paste0(text(6L), "\\par"), paste0(text(7L), "\\par"),
    heading(8L), inline(p[[9L]], "\\\\"), "\\par\\medskip",
    paste0(text(10L), "\\par"), heading(11L),
    paste0(text(12L), "\\par\\smallskip"), text(13L),
    "\\par\\endgroup\\vspace*{6mm}\\clearpage"
  )
}

# 2.2 Recover the four structured abstract labels from Word character styles
paper_abstract <- function(p, inline) {
  body <- inline(p[[15L]])
  labels <- c("Introduction", "Methods", "Results", "Discussion")
  for (label in labels) {
    tag <- paste0("\\textbf{", label, ":}")
    if (!grepl(tag, body, fixed = TRUE)) stop("Missing abstract label.")
    body <- sub(tag, paste0("\\par\\medskip\\noindent ", tag),
                body, fixed = TRUE)
  }
  c(
    "\\pdfbookmark[0]{Abstract}{paper-abstract}",
    paste0("\\AxelHeading{", inline(p[[14L]]), "}"),
    "{\\fontsize{11.5}{16}\\selectfont", body, "\\par\\bigskip\\noindent ",
    inline(p[[16L]]), "\\par}\\clearpage"
  )
}

# 2.3 Use Word paragraph styles to select the heading or paragraph format
paper_prose <- function(p, styles, inline) {
  ids <- 17L:(which(styles == "ReferenceEntry")[1L] - 2L)
  vapply(ids, function(i) {
    s <- styles[i]
    value <- inline(p[[i]])
    if (s == "ManuscriptTitle") {
      return(paste0(
        "\\pdfbookmark[0]{", value, "}{paper-main}\n",
        "\\AxelHeading{", value, "}"
      ))
    }
    if (s %in% c("Titolo1", "Titolo2", "Titolo3")) {
      level <- match(s, c("Titolo1", "Titolo2", "Titolo3"))
      cmd <- c("section", "subsection", "subsubsection")[level]
      return(paste0(
        "\\", cmd, "*{", value, "}\n",
        "\\addcontentsline{toc}{", cmd, "}{", value, "}"
      ))
    }
    if (s == "ResearchQuestion") {
      return(paste0("\\PaperQuestion{", value, "}"))
    }
    paste0(value, "\\par")
  }, "")
}

# 2.4 Give each reference its own hanging paragraph and protect its lines
paper_bibliography <- function(p, styles, inline) {
  ids <- which(styles == "ReferenceEntry")
  stopifnot(length(ids) == 165L)
  c(
    "\\clearpage\\pdfbookmark[0]{References}{paper-bib}",
    paste0("\\AxelHeading{", inline(p[[min(ids) - 1L]]), "}"),
    "\\begingroup\\fontsize{10}{12.7}\\selectfont\\raggedright",
    "\\setlength{\\parskip}{5pt plus 1pt}\\interlinepenalty=10000",
    vapply(ids, function(i) {
      paste0("\\hangindent=1.5em\\hangafter=1\\noindent ",
             inline(p[[i]]), "\\par")
    }, ""),
    "\\endgroup\\clearpage"
  )
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Place each numbered display on one page
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Preserve the text and character styles of every physical Word cell
paper_table_tex <- function(node, i, inline) {
  rows <- lapply(xml2::xml_find_all(node, "./w:tr"), function(tr) {
    vapply(xml2::xml_find_all(tr, "./w:tc"), function(tc) {
      inline(xml2::xml_find_first(tc, "./w:p"), "\\\\")
    }, "", USE.NAMES = FALSE)
  })
  paper_tex_table(i, rows)
}

# 3.2 Use the same images as the Word edition and respect the first crop
paper_displays <- function(p, styles, inline) {
  ids <- which(styles %in% c("TableNumber", "FigureNumber"))
  stopifnot(length(ids) == 9L)
  vapply(seq_along(ids), function(j) {
    k <- ids[j]
    label <- trimws(inline(p[[k]]))
    title <- trimws(inline(p[[k + 1L]]))
    next_id <- if (j < 9L) ids[j + 1L] else length(p) + 1L
    notes <- which(styles == "DisplayNote" & seq_along(p) > k &
                     seq_along(p) < next_id)
    note <- vapply(notes, function(i) {
      s <- trimws(inline(p[[i]]))
      if (!nzchar(s)) return("")
      paste0("\\AxelNote{", s, "}\\vspace{2pt}")
    }, "")
    art <- if (j <= 4L) {
      paper_table_tex(p[[k + 2L]], j, inline)
    } else {
      paste0("\\PaperPlot{", j - 4L, "}")
    }
    stopifnot(identical(label, c(paste("Table", 1:4), paste("Figure", 1:5))[j]))
    paste0(
      "\\pdfbookmark[0]{", label, "}{paper-item-", j, "}\n",
      "\\begin{AxelBlock}\n\\AxelCaption{", label, "}{", title, "}\n",
      art, "\n\\vspace{8pt}\n", paste(note, collapse = "\n"),
      "\n\\end{AxelBlock}"
    )
  }, "")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. START | Read the verified Word package and emit the preprint
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Work only with a checked manuscript produced during the same run
paper_pages <- function() {
  path <- file.path(front_run(), "paper", "manuscript.docx")
  if (!file.exists(path)) stop("Generate the manuscript with WriteR.R first.")
  root <- "paper-assets"
  dir.create(root, showWarnings = FALSE)
  files <- c("word/document.xml", "word/_rels/document.xml.rels",
             sprintf("word/media/image%d.png", 1:5))
  utils::unzip(path, files = files, exdir = root)
  part <- function(i) xml2::read_xml(file.path(root, files[i]))
  body <- xml2::xml_find_first(part(1L), "//w:body")
  p <- xml2::xml_children(body)
  links <- xml2::xml_children(part(2L))
  urls <- setNames(xml2::xml_attr(links, "Target"), xml2::xml_attr(links, "Id"))
  styles <- vapply(p, function(x) {
    s <- xml2::xml_find_first(x, "./w:pPr/w:pStyle")
    if (inherits(s, "xml_missing")) return("")
    paper_attr(s, "w:val")
  }, "", USE.NAMES = FALSE)

  # 4.2 Keep the sequence from the author-approved manuscript
  stopifnot(length(p) == 406L, sum(styles == "DisplayTitle") == 9L)
  inline <- paper_inline(urls)
  blocks <- c(
    paper_cover(p, inline),
    paper_abstract(p, inline),
    paper_prose(p, styles, inline),
    paper_bibliography(p, styles, inline),
    paper_displays(p, styles, inline)
  )
  paste(blocks, collapse = "\n")
}
