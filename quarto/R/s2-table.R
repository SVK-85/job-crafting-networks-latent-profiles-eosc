#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┏┛   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗━   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           S2 | UWES-3 scalability coefficients and standard errors           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Report Mokken scalability for the UWES-3
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Order the items by their approved identifiers
s2_display <- function(data, editorial) {
  ids <- names(editorial$items)
  if (!identical(sort(ids), sort(data$items$variable)))
    results_error("S2 item labels do not match the archived UWES items.")
  items <- data$items[match(ids, data$items$variable), ]

  # 1.2 Match each pair by its two original UWES item numbers
  pair_ids <- combn(ids, 2L)
  keys <- paste(data$pairs$item1, data$pairs$item2)
  ordered <- match(paste(pair_ids[1, ], pair_ids[2, ]), keys)
  if (anyNA(ordered))
    results_error("S2 item pairs are incomplete or duplicated.")
  pairs <- data$pairs[ordered, ]
  number <- function(id) as.integer(sub("^uwes_", "", id))
  labels <- sprintf(
    editorial$pair_label, number(pairs$item1), number(pairs$item2)
  )

  # 1.3 Pair the scale, item and item-pair coefficients with their SEs
  level <- editorial$levels
  decimal <- function(x) sub("^(-?)0[.]", "\\1.", sprintf("%.3f", x))
  cells <- cbind(
    c(level$scale, level$item, "", "", level$pair, "", ""),
    c(data$scale$scale, unlist(editorial$items, use.names = FALSE), labels),
    decimal(c(data$scale$H, items$Hi, pairs$Hij)),
    decimal(c(data$scale$se, items$se, pairs$se))
  )
  colnames(cells) <- unlist(editorial$columns)

  # 1.4 Report both the original and complete-case sample sizes
  note <- sub(
    "{n_analyzed}", data$scale$n_analyzed, editorial$note, fixed = TRUE
  )
  note <- sub("{n_source}", data$scale$n_source, note, fixed = TRUE)
  list(title = editorial$title, cells = cells, note = note)
}
