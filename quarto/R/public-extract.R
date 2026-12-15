#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┳┓ ┏┏┓┓┏┏┳┓┏┓                                 #
#                                ┃┃╲┃┃┃┃┃ ┃ ┗┓                                 #
#                                ┻┛ ┗┣┛┗┛ ┻ ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#               Source files for Supplementary Tables S1 to S17                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Identify the source files for Tables S1–S17
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 List the required outputs in the order each extractor expects
# For example, 09.20 identifies output 20 of Step 09.
public_table_codes <- list(
  T1 = c("05.2", "05.7", "06.2", "06.7", "07.35", "07.4", "07.9",
         "07.14", "07.19", "07.24", "06.1", "07.23"),
  T2 = c("07.29", "07.30", "07.31"),
  T3 = c("05.7", "06.7", "07.35", "05.6", "06.6", "07.38", "07.34"),
  T4 = c("08.4", "08.10", "08.16", "08.22", "08.28", "08.34", "08.38"),
  T5 = c("08.4", "08.6"),
  T6 = c("09.20", "00.3"),
  T7 = c("09.37", "09.4", "00.3"),
  T8 = c("09.38", "09.4"),
  T9 = "10.2",
  T10 = c("11.1", "10.2"),
  T11 = "12.18",
  T12 = c("12.19", "12.2", "12.18", "12.20"),
  T13 = c("12.2", "12.3"),
  T14 = c("12.21", "12.14", "10.2"),
  T15 = c("12.10", "12.2"),
  T16 = "12.16",
  T17 = c("12.22", "12.16")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Match the verified exports to their table-specific extractors
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Load the 17 extractors into a shared local environment
public_aggregates <- local({
  for (i in seq_len(17L)) {
    source(sprintf("R/s%d-extract.R", i), local = TRUE, encoding = "UTF-8")
  }

  # 2.2 Match each table identifier to its position in the inventory
  function(root, catalog) {
    ids <- names(public_table_codes)
    entries <- publication_entries(catalog$components)[seq_along(ids)]
    if (!identical(vapply(entries, "[[", "", "id"), ids)) {
      results_error("Unexpected supplementary table order.")
    }

    # 2.3 Require one file per requested step and output number
    paths <- list.files(root, recursive = TRUE,
                        pattern = "^[0-9]+[.]Step[0-9]{2}_.*[.](csv|txt)$")
    code <- paste(substr(basename(dirname(paths)), 5, 6),
                  sub("[.].*", "", basename(paths)), sep = ".")
    wanted <- unique(unlist(public_table_codes, use.names = FALSE))
    if (anyDuplicated(code[code %in% wanted]) || !all(wanted %in% code)) {
      results_error("Missing or duplicate public table inputs. Missing codes: ",
                    paste(setdiff(wanted, code), collapse = ", "))
    }

    # 2.4 Pass the ordered inputs to the matching extraction function
    index <- setNames(file.path(root, paths), code)
    setNames(lapply(seq_along(ids), function(i) {
      files <- index[public_table_codes[[i]]]
      extract <- get(paste0("extract_s", i), mode = "function")
      extract(files)
    }), ids)
  }
})
