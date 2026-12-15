#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┃┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┻┻  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S11 | Model enumeration indices for the latent profile solutions       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the fit indices for the seven latent profile solutions
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Select tidyLPA Model 1 and order the solutions by profile count
extract_s11 <- function(files) {
  fit <- read.csv(files[["12.18"]])
  fields <- c(
    "Classes", "LogLik", "parameters", "AWE", "CAIC", "CLC", "KIC", "ICL", "n"
  )
  if (!all(c("Model", fields, "BLRT_val") %in% names(fit)))
    results_error("The S11 fit-index export lacks required fields.")
  x <- fit[fit$Model %in% 1L, c(fields, "BLRT_val")]
  x <- x[order(x$Classes), ]

  # 1.2 Require valid fit indices, parameter counts and one common sample size
  if (nrow(x) != 7L ||
      !all(vapply(
        x[fields], function(v) is.numeric(v) && all(is.finite(v)), logical(1)
      )) ||
      !all(x$Classes == 1:7) ||
      any(x$parameters <= 0 | x$parameters != trunc(x$parameters)) ||
      length(unique(x$n)) != 1L || x$n[1L] <= 0 || x$n[1L] != trunc(x$n[1L]))
    results_error(paste0(
      "S11 requires all seven Model 1 solutions, valid parameter counts ",
      "and one sample size."
    ))

  # 1.3 Require a BLRT statistic for each comparison with one fewer profile
  if (!is.numeric(x$BLRT_val) || !is.na(x$BLRT_val[1L]) ||
      !all(is.finite(x$BLRT_val[-1L])))
    results_error(paste0(
      "S11 expects the BLRT statistic to be missing only for the ",
      "one-profile solution."
    ))
  x
}
