#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                          ┏┓┏┓┏┓┏┓┳┓  ┏┳┓┏┓┳┓┓ ┏┓┏┓                           #
#                          ┃┃┣┫┃┃┣ ┣┛   ┃ ┣┫┣┫┃ ┣ ┗┓                           #
#                          ┣┛┛┗┣┛┗┛┛╰   ┻ ┛┗┻┛┗┛┗┛┗┛                           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Aligned columns and spanning headers in the four main tables         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the physical cells of the four manuscript tables
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
paper_tex_table <- function(i, rows) {
  # 1.1 Match each Word row to the number of cells before expanding any span
  stopifnot(length(i) == 1L, i %in% 1:4, is.list(rows))
  shape <- list(
    rep(9L, 7L), rep(14L, 10L), rep(9L, 8L), c(3L, rep(7L, 8L))
  )[[i]]
  if (!identical(unname(lengths(rows)), shape) ||
      !all(vapply(rows, is.character, logical(1))) ||
      anyNA(unlist(rows, use.names = FALSE))) {
    stop("Unexpected manuscript cell structure in Table ", i)
  }

  # 1.2 Reserve the full column width for each coefficient in Table 2
  # The stars occupy the same space regardless of the significance level.
  # This keeps the decimal points aligned even for negative correlations.
  if (i == 2L) {
    columns <- 6:13
    for (j in seq_along(rows)) {
      x <- rows[[j]][columns]
      rows[[j]][columns] <- paste0(
        sub("(\\\\textsuperscript\\{[*]+\\})$", "\\\\rlap{\\1}", x),
        "\\phantom{\\textsuperscript{***}}"
      )
    }
  }

  # 1.3 Keep the two lines of the profile size heading in a single cell
  if (i == 3L) {
    last <- rows[[1L]][9L]
    if (grepl("\\\\", last, fixed = TRUE)) {
      rows[[1L]][9L] <- paste0("\\shortstack[r]{", last, "}")
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Group the two outcomes and align the estimates
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Span the three columns for each outcome in Table 4
  if (i == 4L) {
    for (j in c(1L, 8L, 9L)) {
      cells <- rows[[j]]
      if (j != 1L) {
        if (any(nzchar(cells[c(3L, 4L, 6L, 7L)]))) {
          stop("Additional omnibus or sample size entries in Table 4.")
        }
        cells <- cells[c(1L, 2L, 5L)]
      }
      cells[2:3] <- paste0("\\multicolumn{3}{c}{", cells[2:3], "}")
      rows[[j]] <- cells
    }
  }

  # 2.2 Separate headings from data and set apart the two summary rows
  row_tex <- function(j) {
    paste0(
      if (i == 4L && j == 8L) "\\midrule[.4pt]\n" else "",
      paste(rows[[j]], collapse = " & "), "\\\\\n",
      if (i == 4L && j == 1L) {
        "\\cmidrule(r){2-4}\\cmidrule(l){5-7}\n"
      } else if (j == 1L + (i == 4L)) {
        "\\midrule[.4pt]\n"
      } else ""
    )
  }

  # 2.3 Fit the correlation matrix without scaling its text as an image
  size <- c("10", "9", "9.5", "9.5")[[i]]
  align <- c("lrrrrrrrr", "lrrrrrrrrrrrrr", "crrrrrrrr", "lrrrrrr")[[i]]
  paste0(
    "{\\fontsize{", size, "}{12}\\selectfont",
    "\\setlength{\\tabcolsep}{0pt}\\renewcommand{\\arraystretch}{1.38}",
    "\\noindent\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}",
    align, "@{}}\\toprule[.65pt]\n",
    paste0(vapply(seq_along(rows), row_tex, ""), collapse = ""),
    "\\bottomrule[.65pt]\\end{tabular*}\\par}"
  )
}
