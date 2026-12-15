#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┓┓  ┏┳┓┏┓┳┓┓ ┏┓                               #
#                              ┗┓┃┃   ┃ ┣┫┣┫┃ ┣                                #
#                              ┗┛┻┻   ┻ ┛┗┻┛┗┛┗┛                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S11 | Model enumeration indices for the latent profile solutions       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Format the additional enumeration indices for Table S11
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Preserve the exported sign of ICL and use two decimal places
s11_display <- function(x, editorial) {
  decimal <- function(v) {
    formatted <- formatC(
      v, format = "f", digits = 2L, big.mark = ",", decimal.mark = "."
    )
    sub("^-", "−", formatted)
  }

  # 1.2 Use a dash for the one-profile solution with no BLRT comparison
  blrt <- ifelse(is.na(x$BLRT_val), "—", decimal(x$BLRT_val))
  cells <- cbind(
    sprintf("%d", x$Classes), decimal(x$LogLik), sprintf("%d", x$parameters),
    decimal(x$AWE), decimal(x$CAIC), decimal(x$CLC), decimal(x$KIC),
    decimal(x$ICL), blrt
  )
  colnames(cells) <- unlist(editorial$columns)

  # 1.3 Highlight the single solution retained in the approved table
  retained <- which(x$Classes == editorial$retained_profiles)
  if (length(retained) != 1L)
    results_error("S11 must identify one retained solution.")
  cells[retained, ] <- paste0("**", cells[retained, ], "**")
  list(
    title = editorial$title, cells = cells,
    note = sub("{n}", unique(x$n), editorial$note, fixed = TRUE)
  )
}
