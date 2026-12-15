#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓ ┫  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗┛  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        S3 | Standardized loadings for the retained instrument models         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Read standardized loadings from the retained CFA models
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Require one export for each requested filename suffix
extract_s3 <- function(files) {
  paths <- unname(files)
  source_file <- function(suffix) {
    path <- paths[endsWith(paths, suffix)]
    if (length(path) != 1L)
      results_error("Missing or ambiguous S3 source for ", suffix)
    path
  }

  # 1.2 Verify a common sample size across JCQ-9, JCS-12 and WAMI
  models <- c("Step05_JCQ_9", "Step06_JCS_12", "Step07_WAMI10_BiF2")
  sizes <- vapply(models, function(model) {
    stats <- s1_read_fit(source_file(paste0(model, "_Fit_Indices.csv")))
    n <- stats[["ntotal"]]
    if (n <= 0 || n != trunc(n))
      results_error("Invalid S3 sample size for ", model)
    as.integer(n)
  }, integer(1))
  if (length(unique(sizes)) != 1L)
    results_error("S3 model exports do not support a shared sample size.")

  # 1.3 Check each loading by its factor, item and standardized estimate
  read_loadings <- function(file, field, prefix, count) {
    x <- read.csv(source_file(file), stringsAsFactors = FALSE)
    if (!all(c("lhs", "op", "rhs", field) %in% names(x)))
      results_error("Missing S3 loading fields in ", file)
    x <- x[x$op == "=~", ]
    if (nrow(x) != count ||
        !all(grepl(paste0("^", prefix, "_[0-9]{2}$"), x$rhs)) ||
        !all(is.finite(x[[field]])) || anyDuplicated(x[c("lhs", "rhs")]))
      results_error("Incomplete or ambiguous S3 loadings in ", file)
    x
  }
  jcq <- read_loadings(
    paste0(models[1], "_Parameters.csv"), "std.all", "jcq", 9L
  )
  jcs <- read_loadings(
    paste0(models[2], "_Parameters.csv"), "std.all", "jcs", 12L
  )
  wami <- read_loadings(
    paste0(models[3], "_Loadings.csv"), "est.std", "wami", 20L
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Align the WAMI bifactor loadings
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Verify the three zero covariances between WAMI factors
  p <- read.csv(files[["07.34"]], stringsAsFactors = FALSE)
  factors <- c("wami_self", "wami_world", "wami_general")
  cov <- p[
    p$op == "~~" & p$lhs %in% factors & p$rhs %in% factors & p$lhs != p$rhs,
  ]
  pairs <- paste(pmin(cov$lhs, cov$rhs), pmax(cov$lhs, cov$rhs))
  if (nrow(cov) != 3L || anyDuplicated(pairs) ||
      !all(cov$est == 0 & cov$se == 0))
    results_error("S3 requires three orthogonal WAMI factors.")

  # 2.2 Check the item sets for the general and specific factors
  specific <- wami[which(wami$component == "Specific"), ]
  general <- wami[which(wami$component == "General"), ]
  if (nrow(specific) != 10L || nrow(general) != 10L ||
      !setequal(specific$lhs, c("wami_self", "wami_world")) ||
      !all(general$lhs == "wami_general") ||
      !setequal(specific$rhs, general$rhs))
    results_error(
      "S3 requires one specific and one general loading per WAMI item."
    )

  # 2.3 Join WAMI loadings by item and append them to the JCQ and JCS rows
  domain <- function(x) data.frame(
    factor = x$lhs, item = x$rhs, domain = x$std.all, general = NA_real_
  )
  rows <- rbind(
    domain(jcq), domain(jcs),
    data.frame(
      factor = specific$lhs, item = specific$rhs, domain = specific$est.std,
      general = general$est.std[match(specific$rhs, general$rhs)]
    )
  )
  if (anyDuplicated(rows$item)) results_error("Duplicate item in S3.")
  list(n = sizes[[1L]], rows = rows)
}
