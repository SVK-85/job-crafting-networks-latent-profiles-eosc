#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┏┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                            #
#                           ┗┓┃┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                             #
#                           ┗┛┗╋  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            S4 | Loadings for six job crafting measurement models             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the six Step 08 job crafting models
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Resolve each model comparison or parameter file by its suffix
extract_s4 <- function(files) {
  paths <- unname(files)
  read_export <- function(suffix) {
    path <- paths[endsWith(paths, paste0(".Step08_JC21_", suffix, ".csv"))]
    if (length(path) != 1L)
      results_error("Missing or ambiguous S4 source for ", suffix)
    read.csv(path, stringsAsFactors = FALSE)
  }

  # 1.2 Confirm the shared sample size and the failed M6 post-fit check
  models <- paste0("M", 1:6)
  comparison <- read_export("Model_Comparison")
  ids <- sub(":.*", "", comparison$Model)
  if (!all(c("ntotal", "Post_Check") %in% names(comparison)) ||
      anyDuplicated(ids) || !setequal(ids, models) ||
      anyNA(comparison$ntotal) || length(unique(comparison$ntotal)) != 1L ||
      !isFALSE(comparison$Post_Check[ids == "M6"]))
    results_error(
      "S4 model comparison does not support the common sample size or M6 note."
    )

  # 1.3 Extract standardized loadings and verify the M6 Heywood case
  loadings <- lapply(setNames(models, models), function(model) {
    p <- read_export(paste0(model, "_Parameters"))
    if (!all(c("lhs", "op", "rhs", "std.all") %in% names(p)))
      results_error("S4 missing parameter fields for ", model)
    if (model == "M6") {
      residual <- p$op == "~~" & p$lhs == p$rhs &
        grepl("^jc[qs]_[0-9]+$", p$rhs)
      if (!any(p$std.all[residual] < 0, na.rm = TRUE))
        results_error("S4 negative residual variance requires review.")
    }
    x <- p[p$op == "=~", c("lhs", "rhs", "std.all")]
    if (anyNA(x) || !all(is.finite(x$std.all)) ||
        anyDuplicated(x[c("lhs", "rhs")]))
      results_error("S4 missing or duplicated loadings for ", model)
    x
  })

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Align loadings across measurement models
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Use the seven M1 domains to identify the original 21 indicators
  original <- loadings$M1
  items <- original$rhs
  domains <- original$lhs
  if (length(items) != 21L || anyDuplicated(items) ||
      !all(grepl("^jc[qs]_[0-9]{2}$", items)) ||
      !all(table(domains) == 3L))
    results_error("Unexpected S4 original item structure.")

  # 2.2 Match each item or domain key to its expected factor
  align <- function(block, factors, keys = items) {
    index <- match(keys, block$rhs)
    if (nrow(block) != length(keys) || anyNA(index) ||
        !all(block$lhs[index] == factors))
      results_error(
        "S4 factor or indicator mismatch in ", deparse(substitute(block))
      )
    block$std.all[index]
  }

  # 2.3 Preserve the merged M3 and M4 factors and both sets of M6 loadings
  m5 <- loadings$M5
  m6 <- loadings$M6
  columns <- cbind(
    M1 = original$std.all,
    M2 = align(loadings$M2, "GeneralJC"),
    M3 = align(
      loadings$M3, ifelse(domains %in% c("ISOJR", "RC"), "ISOJR_RC", domains)
    ),
    M4 = align(
      loadings$M4, ifelse(domains %in% c("ICJD", "TC"), "ICJD_TC", domains)
    ),
    M5 = align(m5[m5$lhs != "GeneralJC", ], domains),
    M6_G = align(m6[m6$lhs == "GeneralJC", ], "GeneralJC"),
    M6_S = align(m6[m6$lhs != "GeneralJC", ], domains)
  )

  # 2.4 Report the seven second-order loadings for M5 separately
  higher <- align(m5[m5$lhs == "GeneralJC", ], "GeneralJC", unique(domains))
  list(n = comparison$ntotal[1], items = items, domains = domains,
       loadings = columns, higher = setNames(higher, unique(domains)))
}
