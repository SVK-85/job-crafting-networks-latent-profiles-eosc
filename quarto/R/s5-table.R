#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏━  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┗┓   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗┛   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S5 | Latent correlations for the seven-factor job crafting model       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Display the lower triangle of the M1 correlation matrix
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Encode superscript asterisks separately from Markdown emphasis
s5_superscript <- function(count) {
  ifelse(count == 0L, "", paste0("^", strrep("&#42;", count), "^"))
}

# 1.2 Check the factor labels and the three significance thresholds
s5_display <- function(data, editorial) {
  dimensions <- unlist(editorial$dimensions, use.names = FALSE)
  if (anyDuplicated(dimensions) || !setequal(dimensions, data$factors))
    results_error("S5 editorial dimensions differ from the M1 factors.")
  thresholds <- unlist(editorial$probability_thresholds, use.names = FALSE)
  limits <- as.numeric(thresholds)
  if (length(limits) != 3L || anyNA(limits) || any(diff(limits) >= 0))
    results_error("S5 probability thresholds must be in descending order.")

  # 1.3 Assign stars from unrounded p values using strict inequalities
  pairs <- data$pairs
  stars <- rowSums(outer(pairs$pvalue, limits, "<"))
  r <- sub("^0[.]", ".", sprintf("%.2f", abs(pairs$std.all)))
  r <- ifelse(pairs$std.all < 0, paste0("−", r), r)

  # 1.4 Place each correlation below the diagonal in the approved order
  i <- match(pairs$lhs, dimensions)
  j <- match(pairs$rhs, dimensions)
  number <- seq_along(dimensions)
  triangle <- matrix("", length(number), length(number))
  diag(triangle) <- "—"
  triangle[cbind(pmax(i, j), pmin(i, j))] <- paste0(r, s5_superscript(stars))
  cells <- cbind(paste0(number, ". ", dimensions), triangle)
  colnames(cells) <- c(editorial$factor_heading, number)

  # 1.5 Supply the significance key in Markdown and plain text
  levels <- seq_along(thresholds)
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE),
    probability = paste0(
      s5_superscript(levels), "*p* < ", thresholds, ".", collapse = " "
    ),
    probability_text = paste0(
      strrep("*", levels), "p < ", thresholds, ".", collapse = " "
    )
  )
}
