#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┣┫   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┗┛   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S8 | Pruned latent network edges and standard errors             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format partial correlations and edge status for Table S8
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Report three decimals and use the minus sign for negative estimates
s8_display <- function(data, editorial) {
  x <- data$edges
  decimal <- function(v)
    sub("^-", "−", sub("^(-?)0[.]", "\\1.", sprintf("%.3f", v)))

  # 1.2 Report standard errors and p values only for retained edges
  retained <- !x$fixed
  se <- p <- rep("—", nrow(x))
  se[retained] <- decimal(x$se[retained])
  p[retained] <- ifelse(x$p[retained] < .001, "< .001", decimal(x$p[retained]))

  # 1.3 Preserve the export order and place the second node in column one
  cells <- cbind(
    x$var2, x$var1, decimal(x$est), se, p,
    ifelse(x$fixed, editorial$pruned, editorial$retained)
  )
  colnames(cells) <- unlist(editorial$columns)
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", data$n, editorial$note, fixed = TRUE)
  )
}
