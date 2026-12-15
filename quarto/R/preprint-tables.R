#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┏┓┳┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓┏┓                             #
#                            ┃┃┃┃┣    ┃ ┣┫┣┫┃ ┣ ┗┓                             #
#                            ┣┛┻┛┻    ┻ ┛┗┻┛┗┛┗┛┗┛                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#          Column alignment and spacing for supplementary PDF tables           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Set the column alignment and typography for each table
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
preprint_table <- function(i, spec, rows, layout) {
  # 1.1 Select the alignment pattern for Tables S1 to S25
  config <- layout$tables[[paste0("T", i)]]
  align <- c(
    "lrrrrrr", "llrr", "lllrr", "llrrrrrrr", "lrrrrrrr",
    "lrrrrrrrrr", "llrr", "llrrrl", "lrrrrrrcrrrr", "llrrrr",
    "crrrrrrrr", "ccrrrr", "ccrrrrrrrrr", "llrrrrrr", "llrrrrrr",
    "lcccccrrr", "llrrrrrrr", "lrrrrrrrrr", "lrrrrrrrr", "lrrrrr",
    "llrrc", "llrrc", "llrrrrcc", "llrrc", "llrrrr"
  )[[i]]

  # 1.2 Match the column and row counts to the approved layout
  ncol <- length(config$column_twips)
  stopifnot(nchar(align) == ncol, length(rows) == length(config$row_styles))

  # 1.3 Set the type size, baseline distance and row spacing by table
  dims <- switch(as.character(i),
    "3" = c(9.5, 12, 1.17), "4" = c(9.5, 12, 1.22),
    "10" = , "20" = , "22" = , "24" = c(9.5, 12, 1.09),
    "12" = , "13" = c(9.5, 12, 1.30),
    "14" = c(8.0, 11, 1.58), "16" = c(9, 11, 1.50),
    "17" = c(8, 11, 1.35), "21" = c(8.5, 9.25, 1),
    c(9.5, 12, 1.34)
  )

  # 1.4 Use a decimal point in TeX dimensions regardless of locale
  dims <- format(dims, trim = TRUE, scientific = FALSE, decimal.mark = ".")

  # 1.5 Recover emphasis and script position from the shared run styles
  markers <- c(
    b = "<w:b/>", i = "<w:i/>", sup = "superscript", sub = "subscript"
  )
  tags <- lapply(layout$formats$run, function(r) {
    names(markers)[vapply(markers, grepl, logical(1), x = r, fixed = TRUE)]
  })

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Typeset the approved text and emphasis in each cell
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Split the cell into runs before wrapping long headings
  render_cell <- function(text, code, k, header) {
    parts <- front_segments(text, layout$cell_styles[[code]])
    value <- front_join(parts, function(x) {
      # 2.2 Wrap selected column headings in Tables S9 and S14
      if (header && i == 9L && k %in% c(3:5, 8)) {
        x$text <- sub(" ", "\n", x$text, fixed = TRUE)
      }
      if (header && i == 14L && k == 8L) {
        x$text <- sub("-", "-\n", x$text, fixed = TRUE)
      }

      # 2.3 Keep S5 significance stars from shifting the decimal alignment
      if (i == 5L && grepl("^[*]+$", x$text)) {
        return(paste0("\\rlap{", preprint_inline(x$text, tags[[x$style]]), "}"))
      }

      # 2.4 Apply the run style to text on either side of a line break
      if (!grepl("\n", x$text, fixed = TRUE)) {
        return(preprint_inline(x$text, tags[[x$style]]))
      }
      tokens <- regmatches(x$text, gregexpr("\n", x$text), invert = NA)[[1L]]
      front_join(tokens, function(s) {
        if (s == "\n" || !nzchar(s)) return(s)
        preprint_inline(s, tags[[x$style]])
      })
    })

    # 2.5 Stack multiple lines with the alignment of the parent column
    if (!grepl("\n", value, fixed = TRUE)) return(value)
    lines <- strsplit(value, "\n", fixed = TRUE)[[1L]]
    paste0("\\shortstack[", substr(align, k, k), "]{",
           paste(lines, collapse = "\\\\"), "}")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Assemble rows and distinguish groups of estimates
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Match each cell to its style and identify the header row
  render_row <- function(j) {
    row <- rows[[j]]
    codes <- layout$row_styles[[config$row_styles[[j]]]]
    stopifnot(length(row) + 1L == length(codes))
    cells <- vapply(seq_along(row), function(k) {
      render_cell(row[k], codes[[k + 1L]], k, j == 1L)
    }, "")

    # 3.2 Fit S14 profile contrasts beside the six estimates
    if (i == 14L && j > 1L) {
      cells[2] <- paste0("{\\spaceskip=.25em ", cells[2], "}")
    }

    # 3.3 Span all columns with the S4 second-order loading heading
    if (length(cells) == 1L) {
      cells <- paste0("\\multicolumn{", ncol, "}{@{}l@{}}{", cells, "}")
    }

    # 3.4 Separate row groups according to the structure of each table
    group <- j > 2L && (
      (i %in% c(2:4, 7, 12:15) && nzchar(row[1])) ||
      (i %in% c(10, 17, 21, 22, 24) && row[1] != rows[[j - 1L]][1]) ||
      (i == 16L && j %in% c(3L, 5L))
    )
    gap <- if (i %in% c(10, 21, 22, 24)) "1.5pt" else "4.4pt"
    paste0(if (group) paste0("\\addlinespace[", gap, "]\n") else "",
           paste(cells, collapse = " & "), "\\\\\n",
           if (j == 1L) "\\midrule[.4pt]\n" else "")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Set the full table within the available text width
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Distribute the available space between columns and add the rules
  paste0(
    "{\\fontsize{", dims[1], "}{", dims[2], "}\\selectfont",
    "\\setlength{\\tabcolsep}{0pt}\\renewcommand{\\arraystretch}{",
    dims[3], "}",
    "\\noindent\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}",
    align, "@{}}\\toprule[.65pt]\n",
    front_join(seq_along(rows), render_row),
    "\\bottomrule[.65pt]\\end{tabular*}\\par}"
  )
}
