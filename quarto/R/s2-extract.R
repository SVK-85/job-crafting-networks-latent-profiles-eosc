#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┏┛  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗━  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           S2 | UWES-3 scalability coefficients and standard errors           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Retrieve the UWES-3 scalability coefficients
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Check the Mokken coefficients and their standard errors from Step 07
extract_s2 <- function(files) {
  paths <- unname(files)
  read_block <- function(block, fields, count) {
    file <- paths[
      endsWith(paths, paste0(".Step07_UWES3_Mokken_", block, ".csv"))
    ]
    if (length(file) != 1L)
      results_error("Missing or ambiguous S2 export for ", block)
    x <- read.csv(file, stringsAsFactors = FALSE)
    if (nrow(x) != count || !identical(names(x), fields) || anyNA(x) ||
        !all(is.finite(x[[length(fields) - 1L]])) ||
        !all(is.finite(x$se)) || any(x$se < 0))
      results_error("Unexpected S2 data in ", basename(file))
    x
  }

  # 1.2 Read one scale, three items and all three item pairs
  scale <- read_block(
    "Scale", c("scale", "n_source", "n_analyzed", "H", "se"), 1L
  )
  items <- read_block("Items", c("variable", "Hi", "se"), 3L)
  pairs <- read_block("Pairs", c("item1", "item2", "Hij", "se"), 3L)

  # 1.3 Check the number of complete cases and the UWES item identifiers
  if (scale$scale != "UWES-3" ||
      !is.integer(scale$n_analyzed) || !is.integer(scale$n_source) ||
      scale$n_analyzed <= 0 || scale$n_analyzed > scale$n_source ||
      anyDuplicated(items$variable) ||
      !all(grepl("^uwes_[0-9]{2}$", items$variable)))
    results_error("Unexpected S2 sample counts or item identifiers.")
  list(scale = scale, items = items, pairs = pairs)
}
