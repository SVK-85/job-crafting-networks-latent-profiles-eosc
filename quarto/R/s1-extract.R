#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┏┓┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                            ┗┓┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                            ┗┛┻  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             S1 | Measurement model fit and residual covariances              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Read the measurement model exports
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Retain the original lavaan field names and numerical precision
s1_read_fit <- function(file) {
  fields <- c(
    "chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.robust", "tli.robust",
    "rmsea.robust", "rmsea.ci.lower.robust", "rmsea.ci.upper.robust",
    "rmsea.ci.level", "srmr", "ntotal"
  )
  x <- read.csv(file, stringsAsFactors = FALSE)
  if (!identical(names(x), c("index", "value")) || anyDuplicated(x$index) ||
      !all(fields %in% x$index) || !is.numeric(x$value))
    results_error("S1 missing or ambiguous fit indices in ", basename(file))
  values <- setNames(x$value[match(fields, x$index)], fields)
  if (any(!is.finite(values)))
    results_error("S1 nonfinite fit index in ", basename(file))
  values
}

# 1.2 Extract the item numbers for each residual covariance
s1_residual_pairs <- function(file, prefix) {
  x <- read.csv(file, stringsAsFactors = FALSE)
  if (!all(c("lhs", "op", "rhs") %in% names(x)))
    results_error("S1 invalid parameter export.")
  item <- paste0("^", prefix, "_[0-9]+$")
  pairs <- x[
    x$op == "~~" & x$lhs != x$rhs & grepl(item, x$lhs) & grepl(item, x$rhs),
    c("lhs", "rhs")
  ]
  if (!nrow(pairs) || anyDuplicated(pairs))
    results_error("S1 missing or duplicated residual pairs in ", basename(file))
  as.data.frame(lapply(pairs, function(v) as.integer(sub("^[^_]+_", "", v))))
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Match the ten models to their fit indices
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Derive model identifiers from filenames for Steps 05–07
extract_s1 <- function(files) {
  paths <- unname(files)
  by_model <- function(suffix) {
    selected <- paths[grepl(suffix, paths)]
    keys <- sub(
      suffix, "", sub("^[0-9]+[.]Step0[567]_", "", basename(selected))
    )
    if (anyDuplicated(keys)) results_error("S1 duplicate model export.")
    setNames(selected, keys)
  }
  files <- by_model("_Fit_Indices[.]csv$")
  params <- by_model("_Parameters[.]csv$")
  if (length(files) != 10L ||
      !setequal(names(params), c("JCS_21", "UWES9_Model4")))
    results_error("S1 incomplete fit or parameter mapping.")

  # 2.2 Verify the common sample size and the robust RMSEA intervals
  fit <- as.data.frame(do.call(rbind, lapply(files, s1_read_fit)))
  if (length(unique(fit$ntotal)) != 1L ||
      length(unique(fit$rmsea.ci.level)) != 1L ||
      any(fit$df.scaled != trunc(fit$df.scaled)) ||
      any(fit$ntotal != trunc(fit$ntotal)) ||
      any(fit$pvalue.scaled < 0 | fit$pvalue.scaled > 1) ||
      any(fit$rmsea.ci.lower.robust > fit$rmsea.robust |
          fit$rmsea.ci.upper.robust < fit$rmsea.robust))
    results_error(
      "S1 archived statistics do not support the common heading or note."
    )

  # 2.3 Return the modified JCS and UWES residual pairs for the note
  list(fit = fit, jcs = s1_residual_pairs(params[["JCS_21"]], "jcs"),
       uwes = s1_residual_pairs(params[["UWES9_Model4"]], "uwes"))
}
