#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┳┓┏┓┳┓┓ ┏┓┏┓                                 #
#                                 ┃ ┣┫┣┫┃ ┣ ┗┓                                 #
#                                 ┻ ┛┗┻┛┗┛┗┛┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#          Cell values, headings and display order for all 25 tables           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Prepare table values for both output formats
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Load the shared profile functions and the S1–S17 formatters
frontiers_tables <- local({
  source("R/profile-tables.R", local = TRUE, encoding = "UTF-8")
  for (i in seq_len(17L)) {
    source(sprintf("R/s%d-table.R", i), local = TRUE, encoding = "UTF-8")
  }

  # 1.2 Remove Markdown emphasis before restoring S5 significance stars
  visible <- function(x) {
    x <- gsub("[*~^]", "", as.character(x))
    gsub("&#42;", "*", x, fixed = TRUE)
  }

  # 1.3 Read the editorial settings for the current table
  aggregate_display <- function(i, data, catalog) {
    path <- sprintf("editorial/table-s%d.yml", i)
    settings <- if (i >= 15L) profile_wording(path) else {
      yaml::read_yaml(path, eval.expr = FALSE)
    }

    # 1.4 Pass the BCH comparison target to the S15 formatter
    display <- get(sprintf("s%d_display", i), mode = "function")
    if (i == 15L) {
      display(data, settings, s15_bch_target(catalog))
    } else {
      display(data, settings)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Validate network columns and format headings
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Expand network labels and check the order of the columns
  network_display <- function(i, entry, cells) {
    headings <- unlist(entry$column_headings, use.names = FALSE)
    headings[headings == "Between."] <- "Betweenness"
    headings[headings == "Norm. BEI"] <- "Normalized BEI"
    if (!identical(colnames(cells), headings)) {
      results_error("Unexpected network headers in S", i)
    }

    # 2.2 Require matching row and column labels in the S18 matrix
    if (i == 18L && !identical(headings[-1L], cells[, 1L])) {
      results_error("S18 row/column order differs.")
    }
    list(cells = cells)
  }

  # 2.3 Apply the approved line breaks to long column headings
  header <- function(i, cells) {
    if (i %in% 15:16) {
      return(profile_print_headings(cells, paste0("s", i)))
    }
    h <- colnames(cells)
    wrap <- switch(as.character(i), "17" = 9L, "23" = 3:5, "25" = 5L)
    if (length(wrap)) {
      h[wrap] <- sub(" ", "\n", h[wrap], fixed = TRUE)
    }
    h
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Assemble the 25 tables in publication order
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Match the inputs and inventory entries to their table IDs
  function(inputs, catalog, networks) {
    entries <- publication_entries(catalog$components)[seq_len(25L)]
    ids <- paste0("T", seq_len(25L))
    stopifnot(identical(names(inputs), ids[1:17]),
              identical(vapply(entries, "[[", "", "id"), ids))

    # 3.2 Select the formatter for each aggregate or network table
    lapply(seq_along(entries), function(i) {
      entry <- entries[[i]]
      model <- if (i <= 17L) {
        aggregate_display(i, inputs[[entry$id]], catalog)
      } else {
        network_display(i, entry, networks[[entry$id]])
      }

      # 3.3 Check column counts and missing values before formatting rows
      m <- model$cells
      if (anyNA(m) || ncol(m) != length(entry$column_headings)) {
        results_error("Unexpected columns or missing values in S", i)
      }
      body <- lapply(seq_len(nrow(m)), function(j) visible(m[j, ]))
      # 3.4 Insert the full-width S4 heading after the item rows
      if (i == 4L) {
        body <- append(body, list(visible(model$second_order)),
                       after = model$item_count)
      }

      # 3.5 Count the header when checking the final number of rows
      rows <- c(list(visible(header(i, m))), body)
      if (length(rows) != entry$word_rows_including_header) {
        results_error("Unexpected row count in S", i)
      }
      rows
    })
  }
})
