#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┳┓┏┓┳┓┓ ┏┓  ┏┓                                #
#                                ┃ ┣┫┣┫┃ ┣    ┫                                #
#                                ┻ ┛┗┻┛┗┛┗┛  ┗┛                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Fit and classification of candidate latent profile solutions         #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Match the candidate profile solutions to their classification data
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
paper_t3 <- function(root) {
  # 1.1 Use the verified Step 12 fit and modal classification exports
  path <- file.path(root, "Step12_LPA_and_Auxiliary_Analyses")
  fit <- read.csv(file.path(path, "18.Step12_LPA_Fit_Indices.csv"))
  app <- read.csv(file.path(path, "19.Step12_LPA_APP_By_Profile.csv"))
  fields <- c("AIC", "BIC", "SABIC", "Entropy", "n", "n_min")
  stopifnot(
    all(c("Model", "Classes", fields, "BLRT_p") %in% names(fit)),
    all(c("Model", "Classes", "Class", "N", "APP") %in% names(app)),
    all(fit$Model == 1L), all(app$Model == 1L),
    all(is.finite(as.matrix(fit[fields]))), length(unique(fit$n)) == 1L
  )

  # 1.2 Check the class labels, modal counts and BLRT availability
  fit <- fit[order(fit$Classes), ]
  app <- app[order(app$Classes, app$Class), ]
  k <- fit$Classes
  stopifnot(
    identical(k, 1:7), identical(app$Classes, rep(k, k)),
    identical(app$Class, sequence(k)), all(app$N > 0),
    all(app$APP > 0 & app$APP <= 1),
    identical(is.na(fit$BLRT_p), k == 1L),
    all(fit$BLRT_p[-1L] >= 0 & fit$BLRT_p[-1L] <= 1)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Format the fit criteria and membership summaries for Table 3
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Word stores a line break between Smallest and profile in this header
  header <- c(
    "Profiles", "AIC", "BIC", "SABIC", "Entropy", "Min. APP", "Max. APP",
    "BLRT p", "Smallestprofile (%)"
  )
  probability <- function(x, digits) {
    sub("^0[.]", ".", sprintf("%.*f", digits, x))
  }

  # 2.2 Compute the smallest share from the original modal assignments
  body <- lapply(k, function(i) {
    current <- app[app$Classes == i, ]
    share <- min(current$N) / fit$n[i]
    if (sum(current$N) != fit$n[i] || abs(share - fit$n_min[i]) > 1e-12)
      stop("Table 3 classification counts disagree for K = ", i)

    # 2.3 Use the range of APP across profiles, distinct from the CP range
    # The single-profile model has no informative classification comparison.
    quality <- if (i == 1L) {
      rep("\u2014", 4L)
    } else {
      c(
        probability(c(fit$Entropy[i], range(current$APP)), 2L),
        probability(fit$BLRT_p[i], 3L)
      )
    }
    criteria <- c(fit$AIC[i], fit$BIC[i], fit$SABIC[i])
    c(as.character(i), sprintf("%.2f", criteria), quality,
      sprintf("%.1f", 100 * share))
  })
  c(list(header), body)
}
