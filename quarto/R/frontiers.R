#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                             ┏┓┳┓┏┓┓ ┏┏┳┓┳┏┓┳┓┏┓                              #
#                             ┣ ┣┛┃┃┃╲┃ ┃ ┃┣ ┣┛┗┓                              #
#                             ┻ ┛╰┗┛┛ ┗ ┻ ┻┗┛┛╰┗┛                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Approved content for the Word and PDF editions of the supplement       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Prepare the shared reporting functions
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the approved editorial records without simplifying arrays
front_dir <- "editorial/frontiers"
front_read <- function(file) {
  jsonlite::read_json(file.path(front_dir, file), simplifyVector = FALSE)
}

# 1.2 Separate cell values before hashing to preserve empty positions
front_hash <- function(x) {
  digest::digest(
    enc2utf8(paste(x, collapse = "\u001f")),
    algo = "sha256", serialize = FALSE
  )
}

# 1.3 Escape XML characters in labels and text
front_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

# 1.4 Load the extraction and display functions into one environment
front_source <- function() {
  target <- environment(front_source)
  source("R/results.R", local = target, encoding = "UTF-8")
  for (module in c("preview", "public-extract", "network-source",
                   "figure-source", "frontiers-tables",
                   "frontiers-references")) {
    source(paste0("R/", module, ".R"), local = target, encoding = "UTF-8")
  }
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Reconstruct the supplement from verified results
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
front_build <- function(root, sums) {
  # 2.1 Verify the results and the approved editorial files
  verify_public(root, sums)
  contract <- front_read("approved.json")
  for (path in names(contract$assets)) {
    if (!file.exists(path) || results_hash(path) != contract$assets[[path]]) {
      stop("Missing or altered input: ", path)
    }
  }

  # 2.2 Require a checksum for each input named in the inventory
  catalog <- jsonlite::read_json(
    "inventory/components.json", simplifyVector = FALSE
  )
  mapping <- unlist(
    lapply(catalog$components, "[[", "paths"), use.names = FALSE
  )
  if (!all(mapping %in% names(sums))) stop("Unverified reporting input.")
  # 2.3 Combine the aggregate and network tables with their labels
  values <- frontiers_tables(
    public_aggregates(root, catalog), catalog, public_networks(root)
  )
  labels <- function(name)
    yaml::read_yaml(file.path(front_dir, name), eval.expr = FALSE)
  tables <- labels("tables.yml")
  figures <- labels("figures.yml")
  refs <- frontiers_references()
  stopifnot(identical(names(tables), paste0("T", 1:25)),
            identical(names(figures), paste0("F", 1:17)), length(values) == 25L)
  # 2.4 Compare the count and hash of the cells in each table
  for (i in seq_along(values)) {
    cells <- unlist(values[[i]], use.names = FALSE)
    if (length(cells) != contract$table_cells[[i]] ||
        front_hash(cells) != contract$table_sha256[[i]]) {
      stop("The generated cell values differ from the approved Table S", i)
    }
  }

  # 2.5 Verify captions, notes, references and links for both formats
  plain <- function(s) gsub("</?(sub|sup|b|i)>", "", s, perl = TRUE)
  lines <- "Supplementary Material"
  for (i in seq_along(tables)) {
    lines <- c(lines, paste(front_label("Table", i), tables[[i]]$title),
               plain(tables[[i]]$notes))
  }
  for (i in seq_along(figures)) {
    lines <- c(lines, "", paste(front_label("Figure", i), figures[[i]]$title,
                                plain(figures[[i]]$note)))
  }
  lines <- c(lines, "References", vapply(refs, front_ref_text, ""))
  if (!identical(vapply(lines, front_hash, "", USE.NAMES = FALSE),
                 unlist(contract$paragraph_sha256, use.names = FALSE)) ||
      front_hash(vapply(refs, "[[", "", "url")) != contract$links_sha256) {
    stop("The approved wording, references or link targets have changed.")
  }
  list(values = values, tables = tables, figures = figures, refs = refs,
       layout = front_read("layout.json"), contract = contract)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Interpret inline styles and table layout records
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Parse emphasis and script tags while preserving text such as p < .001
front_parts <- function(text) {
  tags <- gregexpr("</?(b|i|sup|sub)>", text, perl = TRUE)
  parts <- regmatches(text, tags, invert = NA)[[1L]]
  active <- character()
  out <- list()
  for (token in parts) {
    if (grepl("^<(b|i|sup|sub)>$", token)) {
      active <- c(active, substr(token, 2L, nchar(token) - 1L))
    } else if (grepl("^</(b|i|sup|sub)>$", token)) {
      if (!length(active) ||
          tail(active, 1L) != substr(token, 3L, nchar(token) - 1L)) {
        stop("Mismatched inline tag: ", token)
      }
      active <- head(active, -1L)
    } else if (nzchar(token)) {
      out[[length(out) + 1L]] <- list(text = token, style = active)
    }
  }
  if (length(active)) stop("Missing closing inline tag.")
  out
}

# 3.2 Match each cell to its border, paragraph and text styles
front_segments <- function(text, fmt) {
  if (length(fmt) == 2L && nzchar(text))
    stop("Unexpected value in an empty cell.")
  out <- list()
  if (length(fmt) == 2L) return(out)
  # 3.3 Read style and length pairs after the two cell properties
  # A length of -1 takes all remaining text. A length of -2 leaves the
  # trailing significance stars for the next run.
  for (i in seq.int(3L, length(fmt), by = 2L)) {
    n <- fmt[[i + 1L]]
    if (n == -1L) n <- nchar(text)
    if (n == -2L) n <- nchar(sub("[*]+$", "", text))
    stopifnot(n >= 0L, n <= nchar(text))
    out[[length(out) + 1L]] <- list(
      text = substr(text, 1L, n), style = fmt[[i]]
    )
    text <- substring(text, n + 1L)
  }
  if (nzchar(text)) stop("Layout did not consume the entire cell.")
  out
}

# 3.4 Join text runs and apply consistent labels across formats
front_join <- function(items, fun) paste0(vapply(items, fun, ""), collapse = "")
front_ref_text <- function(item)
  paste0(item$before, item$italic, item$after, item$label)
front_label <- function(kind, i) sprintf("Supplementary %s S%d.", kind, i)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Assemble the pages for the selected output format
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Locate the temporary build directory created by WriteR.R
front_run <- function() {
  path <- Sys.getenv("AXELF_BUILD_TMP")
  if (!nzchar(path) || !dir.exists(path)) {
    stop(
      "Use Rscript WriteR.R. Quarto requires its verified temporary sources."
    )
  }
  path
}

# 4.2 Map each figure number to its rendered PNG
front_figure_path <- function(i)
  file.path(front_run(), "figures", sprintf("S%02d.png", i))
# 4.3 Rebuild the document and check the PNGs before rendering
front_render_inputs <- function() {
  root <- front_run()
  sums <- read_sums(file.path(root, "inputs.sha256"))
  doc <- front_build(file.path(root, "snapshot", "Results"), sums)
  images <- read_sums(file.path(root, "png.sha256"))
  for (i in seq_len(17)) {
    if (!identical(results_hash(front_figure_path(i)),
                   images[[paste0("F", i)]])) {
      stop("Changed temporary image S", i)
    }
  }
  doc
}

# 4.4 Send the title, tables, figures and references to the writer in order
front_pages <- function(doc, writer) {
  output <- c(writer$title("Supplementary Material"))
  for (i in seq_along(doc$tables)) {
    output <- c(output, writer$table(i, doc$tables[[i]], doc$values[[i]]))
  }
  for (i in seq_along(doc$figures)) {
    output <- c(output, writer$figure(i, doc$figures[[i]]))
  }
  output <- c(output, writer$references(doc$refs))
  paste0(output, collapse = "\n")
}
