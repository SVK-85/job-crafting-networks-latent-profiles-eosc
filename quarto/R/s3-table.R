#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓ ┫   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗┛   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        S3 | Standardized loadings for the retained instrument models         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Display domain and general factor loadings
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Order the rows by the approved factor sequence and item number
s3_display <- function(data, editorial) {
  rows <- data$rows
  factors <- names(editorial$dimensions)
  if (!setequal(rows$factor, factors))
    results_error("S3 factor labels differ from the archive.")
  rows <- rows[order(match(rows$factor, factors), rows$item), ]
  instrument <- sub("_.*$", "", rows$item)
  if (!setequal(instrument, names(editorial$instruments)))
    results_error("S3 instrument labels differ from the archive.")

  # 1.2 Print each instrument and dimension once per group
  labels <- paste0(
    "**", unlist(editorial$instruments[instrument], use.names = FALSE), "**"
  )
  labels[duplicated(instrument)] <- ""
  dimensions <- unlist(editorial$dimensions[rows$factor], use.names = FALSE)
  dimensions[duplicated(rows$factor)] <- ""

  # 1.3 Use a dash for items without a general factor loading
  decimal <- function(x) {
    text <- sub("^0[.]", ".", sprintf("%.3f", abs(x)))
    ifelse(is.na(x), "—", ifelse(x < 0, paste0("−", text), text))
  }
  cells <- cbind(
    labels, dimensions, rows$item, decimal(rows$domain), decimal(rows$general)
  )
  colnames(cells) <- unlist(editorial$columns)
  list(title = editorial$title, cells = cells,
       note = sub("{n}", data$n, editorial$note, fixed = TRUE))
}
