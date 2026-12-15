#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┳┓┏┓┏┓┳┓┳┓ ┏┏┳┓                               #
#                              ┃┃┣┛┣ ┃┃┣┛┃┃╲┃ ┃                                #
#                              ┣┛┛╰┗┛┣┛┛╰┻┛ ┗ ┻                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                 LaTeX output for the supplementary preprint                  #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Prepare text and inline formatting for LuaLaTeX
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Load the table renderer before composing any page
source("R/preprint-tables.R", encoding = "UTF-8")

# 1.2 Map reserved characters, Greek letters and superscript numerals
preprint_inline <- function(text, style = character()) {
  map <- c(
    "\\" = "\\textbackslash{}", "{" = "\\{", "}" = "\\}", "%" = "\\%",
    "$" = "\\$", "_" = "\\_", "&" = "\\&", "#" = "\\#",
    "~" = "\\textasciitilde{}",
    "^" = "\\textasciicircum{}", "α" = "\\(\\alpha\\)", "γ" = "\\(\\gamma\\)",
    "Δ" = "\\(\\Delta\\)", "λ" = "\\(\\lambda\\)", "χ" = "\\(\\chi\\)",
    "ω" = "\\(\\omega\\)",
    "¹" = "\\textsuperscript{1}", "²" = "\\textsuperscript{2}"
  )

  # 1.3 Replace each input character once to avoid escaping TeX commands
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  used <- chars %in% names(map)
  chars[used] <- map[chars[used]]
  value <- paste0(chars, collapse = "")

  # 1.4 Apply emphasis and script positions in the supplied order
  commands <- c(
    b = "textbf", i = "textit", sup = "textsuperscript", sub = "textsubscript"
  )
  for (tag in style) value <- paste0("\\", commands[[tag]], "{", value, "}")
  value
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Set page bookmarks and captions for the preprint
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
front_preprint <- function(layout) {
  # 2.1 Initialize the heading and parse inline styles in notes
  heading <- ""
  rich <- function(s) {
    front_join(front_parts(s), function(x) preprint_inline(x$text, x$style))
  }

  # 2.2 Bookmark each table or figure and keep its contents together
  block <- function(label, dest, content) {
    paste0("\\pdfbookmark[0]{", sub("[.]$", "", label), "}{", dest, "}\n",
           "\\begin{AxelBlock}\n", content, "\n\\end{AxelBlock}\n")
  }

  # 2.3 Break selected long titles at phrase boundaries
  caption <- function(kind, i, title) {
    tails <- c(
      T6 = "Estimated Using", T9 = "of the JCQ-9", T10 = "of the JCQ-9",
      T12 = "Across the Latent", T13 = "Across the Latent",
      T14 = "Across Latent",
      F6 = "Across the Five", F8 = "Used in the Observed-Score",
      F14 = "With Highlighted", F17 = "of Normalized One-Step"
    )
    id <- paste0(substr(kind, 1, 1), i)
    if (id %in% names(tails)) {
      tail <- tails[[id]]
      title <- sub(paste0(" ", tail), paste0("\n", tail), title, fixed = TRUE)
    }
    text <- vapply(
      strsplit(title, "\n", fixed = TRUE)[[1]], preprint_inline, ""
    )
    paste0("\\AxelCaption{", front_label(kind, i), "}{",
           paste(text, collapse = "\\\\"), "}\n")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Compose the table, figure and reference pages
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Place the document heading on the first table page
  list(
    title = function(text) {
      heading <<- paste0("\\AxelHeading{", preprint_inline(text), "}\n")
      ""
    },

    # 3.2 Keep each table with its caption and all associated notes
    table = function(i, spec, rows) {
      notes <- vapply(
        spec$notes, function(s) paste0("\\AxelNote{", rich(s), "}"), ""
      )
      body <- paste0(
        if (i == 1L) heading else "",
        caption("Table", i, spec$title),
        preprint_table(i, spec, rows, layout),
        "\n\\vspace{8pt}\n", paste(notes, collapse = "\n\\vspace{2pt}\n")
      )
      block(front_label("Table", i), paste0("table-", i), body)
    },

    # 3.3 Fit the plot above its legend without changing its aspect ratio
    figure = function(i, spec) {
      body <- paste0(
        paste0(
          "{\\centering\\includegraphics[width=\\linewidth,",
          "height=.69\\textheight,"
        ),
        "keepaspectratio]{", front_figure_path(i), "}\\par}\\vspace{12pt}\n",
        caption("Figure", i, spec$title), "\\AxelNote{", rich(spec$note), "}"
      )
      block(front_label("Figure", i), paste0("figure-", i), body)
    },

    # 3.4 Keep each reference intact across the three bibliography pages
    references = function(entries) {
      pages <- list(1:10, 11:21, 22:32)
      stopifnot(identical(unlist(pages), seq_along(entries)))

      # 3.5 Use hanging indents and keep each linked label on one line
      entry <- function(j) {
        item <- entries[[j]]
        stopifnot(grepl("^https://[a-zA-Z0-9./:_-]+$", item$url))
        paste0(
          "{\\hangindent=1.5em\\hangafter=1\\noindent ",
          preprint_inline(item$before), preprint_inline(item$italic, "i"),
          preprint_inline(item$after), "\\href{", item$url, "}{\\mbox{",
          preprint_inline(item$label), "}}\\par}"
        )
      }

      # 3.6 Set one bookmark and heading for the entire reference list
      sections <- vapply(seq_along(pages), function(i) {
        records <- vapply(pages[[i]], entry, "")
        paste0(
          if (i == 1L) "\\pdfbookmark[0]{References}{references}\n" else "",
          "\\begin{AxelBlock}\n",
          if (i == 1L) "\\AxelHeading{References}\n" else "",
          "\\raggedright\\fontsize{11}{14}\\selectfont\n",
          paste(records, collapse = "\n\\vspace{7pt}\n"),
          "\n\\end{AxelBlock}\n"
        )
      }, "")
      paste(sections, collapse = "\n")
    }
  )
}
