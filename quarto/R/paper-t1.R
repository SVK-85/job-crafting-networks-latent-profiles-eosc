#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┳┓┏┓┳┓┓ ┏┓  ┓                                #
#                                 ┃ ┣┫┣┫┃ ┣   ┃                                #
#                                 ┻ ┛┗┻┛┗┛┗┛  ┻                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            Fit indices for the six alternative measurement models            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the joint measurement models against the Step 08 exports
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Align the six CFA fits by model identifier before rounding
paper_t1 <- function(root) {
  read_fit <- function(file) {
    path <- file.path(root, "Step08_JCS_JCQ_CFA", file)
    utils::read.csv(path, stringsAsFactors = FALSE)
  }
  fit <- read_fit("38.Step08_JC21_Model_Comparison.csv")
  models <- paste0("M", 1:6)
  index <- sub(":.*$", "", fit$Model)
  fields <- c(
    "ntotal", "chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.robust",
    "tli.robust", "rmsea.robust", "rmsea.ci.lower.robust",
    "rmsea.ci.upper.robust", "srmr", "aic", "bic"
  )
  flags <- c("Converged", "Post_Check")
  if (!all(c("Model", fields, flags) %in% names(fit)) ||
      anyDuplicated(index) || !setequal(index, models) ||
      !all(vapply(fit[fields], function(x) {
        is.numeric(x) && all(is.finite(x))
      }, logical(1)))) {
    stop("Table 1 requires six distinct CFA models with complete fit indices.")
  }
  fit <- fit[match(models, index), ]

  # 1.2 Confirm the scaled tests and the single failed post-fit check
  if (!isTRUE(all(fit$Converged)) ||
      !identical(fit$Post_Check, models != "M6") ||
      length(unique(fit$ntotal)) != 1L || any(fit$ntotal <= 0) ||
      any(fit$df.scaled <= 0 | fit$df.scaled != trunc(fit$df.scaled)) ||
      any(fit$pvalue.scaled < 0 | fit$pvalue.scaled >= .001) ||
      any(fit$rmsea.ci.lower.robust > fit$rmsea.robust |
          fit$rmsea.robust > fit$rmsea.ci.upper.robust)) {
    stop("The Step 08 fit statistics no longer support the Table 1 notes.")
  }

  # 1.3 Reconcile the comparison with each fit and recover the CI level
  levels <- vapply(seq_along(models), function(i) {
    file <- sprintf("%d.Step08_JC21_M%d_Fit_Indices.csv", 6L * i - 1L, i)
    model <- read_fit(file)
    required <- c(fields, "rmsea.ci.level")
    if (!all(c("index", "value") %in% names(model)) ||
        anyDuplicated(model$index) || !all(required %in% model$index) ||
        !identical(model$value[match(fields, model$index)],
                   as.numeric(fit[i, fields]))) {
      stop("Table 1 disagrees with the fit export for ", models[i], ".")
    }
    model$value[model$index == "rmsea.ci.level"]
  }, numeric(1))
  level <- unique(levels)
  if (length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1) {
    stop("Table 1 requires one confidence level across all six models.")
  }

  # 1.4 Verify that the negative M6 residual belongs to JCQ-03
  par <- read_fit("34.Step08_JC21_M6_Parameters.csv")
  if (!all(c("op", "lhs", "rhs", "est") %in% names(par))) {
    stop("Missing variance fields for the Table 1 footnote.")
  }
  item <- par$op == "~~" & par$lhs == par$rhs &
    grepl("^jc[qs]_[0-9]+$", par$lhs)
  variance <- par$est[item]
  if (!all(is.finite(variance)) ||
      !identical(par$lhs[item][variance < 0], "jcq_03")) {
    stop("Review the item-specific M6 footnote in Table 1.")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Format the scaled tests, robust fit indices and information criteria
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Preserve the superscript marker and the nonbreaking space before it
  models[!fit$Post_Check] <- paste0(models[!fit$Post_Check], "\u00a0a")
  header <- c(
    "Model", "χ2", "df", "CFI", "TLI", sprintf("RMSEA [%g%% CI]", 100 * level),
    "SRMR", "AIC", "BIC"
  )

  # 2.2 Apply the manuscript precision only after checking all estimates
  decimal <- function(x) sub("^0[.]", ".", sprintf("%.3f", x))
  rmsea <- sprintf(
    "%s [%s, %s]", decimal(fit$rmsea.robust),
    decimal(fit$rmsea.ci.lower.robust), decimal(fit$rmsea.ci.upper.robust)
  )
  rows <- cbind(
    models, sprintf("%.2f", fit$chisq.scaled), sprintf("%d", fit$df.scaled),
    decimal(fit$cfi.robust), decimal(fit$tli.robust), rmsea, decimal(fit$srmr),
    sprintf("%.2f", fit$aic), sprintf("%.2f", fit$bic)
  )
  c(list(header), lapply(seq_len(nrow(rows)), function(i) unname(rows[i, ])))
}
