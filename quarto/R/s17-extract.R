#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                           ┏┓┓━┓  ┏┓┓ ┏┏┳┓┳┓┏┓┏┓┏┳┓                           #
#                           ┗┓┃ ┃  ┣  ╳  ┃ ┣┛┣┫┃  ┃                            #
#                           ┗┛┻ ╹  ┗┛┛ ┗ ┻ ┛╰┛┗┗┛ ┻                            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       S17 | Pairwise demographic comparisons across the five profiles        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Verify the three families of pairwise demographic tests
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
extract_s17 <- function(files) {
  # 1.1 Match each demographic variable to the same ten ordered contrasts
  tests <- read.csv(files[["12.22"]], stringsAsFactors = FALSE)
  final <- read.csv(files[["12.16"]], stringsAsFactors = FALSE)
  variables <- c("Age", "Gender", "Education")
  pairs <- utils::combn(LETTERS[1:5], 2L)
  expected <- paste(pairs[1, ], pairs[2, ], sep = " - ")
  if (!identical(tests$Variable, rep(variables, each = 10L)) ||
      !identical(tests$contrast, rep(expected, 3L)) ||
      !all(is.finite(tests$p_value) & is.finite(tests$p_Holm)) ||
      any(tests$p_value < 0 | tests$p_value > tests$p_Holm | tests$p_Holm > 1))
    results_error(
      "S17 requires the three ordered families of profile contrasts."
    )

  # 1.2 Recompute the Holm adjustment separately for each variable
  for (v in variables) {
    x <- tests[tests$Variable == v, ]
    adjusted <- stats::p.adjust(x$p_value, "holm")
    if (any(abs(adjusted - x$p_Holm) > 1e-10 * adjusted))
      results_error("Inconsistent S17 Holm correction for ", v)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Check age differences and joint tests of categorical distributions
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Separate differences in years from gender and education contrasts
  age_fields <- c(
    "Difference_years", "SE_difference_years",
    "CI95_lower_years_pointwise", "CI95_upper_years_pointwise", "Wald_z"
  )
  age <- tests[
    tests$Variable == "Age",
    c("contrast", age_fields[1:2], "df", age_fields[3:5], "p_value", "p_Holm")
  ]
  categorical <- tests[
    tests$Variable != "Age",
    c("Variable", "contrast", "df", "Wald_chisq", "p_value", "p_Holm")
  ]
  rownames(categorical) <- NULL
  if (!all(is.finite(as.matrix(age[age_fields]))) || !all(age$df == Inf) ||
      any(age$SE_difference_years <= 0) ||
      !all(is.finite(categorical$Wald_chisq)) ||
      any(categorical$Wald_chisq < 0) ||
      !all(categorical$df == rep(1:2, each = 10L)))
    results_error(
      "Invalid S17 standard errors, Wald statistics or degrees of freedom."
    )

  # 2.2 Verify Wald tests and pointwise 95% confidence limits for age
  z <- age$Difference_years / age$SE_difference_years
  margin <- stats::qnorm(.975) * age$SE_difference_years
  # The archived categorical chi-square statistics have three decimal places.
  chi <- stats::qchisq(categorical$p_value, categorical$df, lower.tail = FALSE)
  if (any(abs(z - age$Wald_z) > 1e-10) ||
      any(abs(age$Difference_years - margin -
              age$CI95_lower_years_pointwise) > 1e-10) ||
      any(abs(age$Difference_years + margin -
              age$CI95_upper_years_pointwise) > 1e-10) ||
      any(abs(2 * stats::pnorm(-abs(z)) - age$p_value) > 1e-10) ||
      any(abs(chi - categorical$Wald_chisq) > .00050001))
    results_error("Inconsistent S17 Wald tests or pointwise intervals.")

  # 2.3 Check the direction of each difference against the rounded age means
  sizes <- unique(final[c("Variable", "N_valid")])
  means <- as.numeric(unlist(final[final$Variable == "Age", LETTERS[1:5]]))
  if (!identical(sizes$Variable, variables) || anyNA(sizes) ||
      any(sizes$N_valid <= 0) || length(means) != 5L ||
      any(abs(-combn(means, 2L, diff) - age$Difference_years) > .01000001))
    results_error(
      "S17 sample sizes or contrasts differ from the demographic final table."
    )
  list(
    age = age, categorical = categorical,
    counts = setNames(sizes$N_valid, sizes$Variable),
    pairs = do.call(rbind, strsplit(tests$contrast, " - ", fixed = TRUE))
  )
}
