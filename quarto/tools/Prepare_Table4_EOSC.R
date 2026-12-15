#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┏┳┓┏┓┳┓┓ ┏┓  ┏┓                                #
#                                ┃ ┣┫┣┫┃ ┣   ┃┃                                #
#                                ┻ ┛┗┻┛┗┛┗┛  ┗╋                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        Export BCH mean uncertainty from the original EOSC EU Node run        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# Rscript --vanilla tools/Prepare_Table4_EOSC.R [results_directory]
# Read trusted, local EOSC outputs only. No analysis, network access or upload.

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the original run and its published summary files
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
export_table4 <- function(root) {
  # 1.1 Resolve an explicit results directory and completed launcher run
  old <- options(OutDec = ".")
  on.exit(options(old), add = TRUE)
  run <- "run_20261214_172739_57733"
  # This commit contains the published inputs used to verify CSV 23.
  commit <- "38622a6fb49d5765490e9549ed8bba407e359c92"
  root <- normalizePath(root, mustWork = TRUE)
  logs <- file.path(dirname(root), "logs")
  step <- "Step12_LPA_and_Auxiliary_Analyses"
  tab <- file.path(root, step)
  rds <- file.path(tab, "17.Step12_Reporting_Objects.rds")
  record <- file.path(logs, run, "run_outcome.csv")
  dest <- path.expand("~/AxelF_EOSC_Table4")
  if (file.exists(dest) || isTRUE(nzchar(Sys.readlink(dest), keepNA = TRUE)))
    stop("Output already exists. The existing export has been left intact.")
  if (dir.exists(file.path(logs, ".launcher-lock")) || !file.exists(record))
    stop("Check that the original launcher run has finished and is available.")
  result <- read.csv(record, colClasses = "character")
  stopifnot(
    nrow(result) == 1L, identical(result$outcome, "COMPLETED"),
    identical(result$through, "15")
  )
  if ("run_directory" %in% names(result))
    stopifnot(identical(basename(result$run_directory), run))

  # 1.2 Match original files to commit-pinned SHA-256 values
  sha <- function(path) {
    stopifnot(file_test("-f", path), !nzchar(Sys.readlink(path)))
    if (requireNamespace("digest", quietly = TRUE))
      return(digest::digest(file = path, algo = "sha256", serialize = FALSE))
    if (!nzchar(Sys.which("sha256sum"))) stop("Missing sha256sum or digest.")
    line <- system2("sha256sum", stdin = path, stdout = TRUE)
    stopifnot(length(line) == 1L, is.null(attr(line, "status")))
    substr(line, 1L, 64L)
  }
  file14 <- file.path(tab, "14.Step12_LCPA_BCH_Final_Table.csv")
  scores <- file.path(
    root, "Step10_Scores_and_Reliability",
    "2.Step10_Score_Descriptives_and_Reliability.csv"
  )
  hashes <- c(
    "c6197f9b1703e9d03c3640d0d7aca68c272d1ba0d022756b006a684169ddad90",
    "9371e27fe35a743cfcf569f7b510126b0daea095dcedcb60b0fac8e483b9a4ee"
  )
  originals <- function() vapply(
    c(file14, scores, rds), sha, "", USE.NAMES = FALSE
  )
  start <- originals()
  if (!identical(start[1:2], hashes))
    stop("The original Step 10 or Step 12 CSV differs from GitHub.")

  # 1.3 Check the previous private receipt when it is still available
  previous <- path.expand("~/AxelF_EOSC_Step12/private/provenance.txt")
  if (file.exists(previous)) {
    expected <- paste(start[3L], file.path(step, basename(rds)), sep = "  ")
    if (!expected %in% readLines(previous, warn = FALSE))
      stop("Private source differs from the original Step 12 receipt.")
  }
  message("Use only trusted RDS objects from the original EOSC machine.")

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Authenticate the aggregate comparisons and check the stored means
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Reproduce the original export encoding with 17 significant digits
  encode <- function(data, path) {
    fields <- lapply(data, function(x) {
      y <- if (is.double(x)) sprintf("%.17g", x) else as.character(x)
      if (anyNA(y) || any(grepl('[,"\r\n]', y))) stop("Unexpected CSV cell.")
      y
    })
    lines <- c(
      paste(names(data), collapse = ","),
      do.call(paste, c(fields, sep = ","))
    )
    writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), path)
  }

  # 2.2 Verify the 20 pairwise contrasts against the published Step 12 CSV
  saved <- readRDS(rds)$Outcomes
  pairs <- as.data.frame(saved$pairwise)[c(
    "Outcome", "contrast", "Profile_1", "Profile_2", "difference_z",
    "SE_difference_z", "df", "CI95_lower_z_pointwise",
    "CI95_upper_z_pointwise", "Wald_z", "p_value", "p_Holm",
    "significant_Holm"
  )]
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  encode(pairs, tmp)
  published <-
    "368716a255fc9120c6e918cc5214a1d2595778f373422abc8686c9842a360fde"
  if (!identical(sha(tmp), published))
    stop("Stored BCH contrasts differ from the published CSV 21.")

  # 2.3 Select only the six aggregate fields required for the two outcomes
  out <- as.data.frame(saved$means_and_letters)[c(
    "Outcome", "Profile_number", "Mean_raw", "SE_mean_raw",
    "CI95_lower_raw_pointwise", "CI95_upper_raw_pointwise"
  )]
  tasks <- c("WAMI_total", "UWES3_total")
  idx <- order(match(out$Outcome, tasks), out$Profile_number)
  out <- out[idx, ]
  stopifnot(
    identical(as.character(out$Outcome), rep(tasks, each = 5L)),
    identical(as.integer(out$Profile_number), rep(1:5, 2L)),
    all(out$Profile_number == rep(1:5, 2L)),
    all(vapply(out[2:6], is.numeric, TRUE)),
    all(is.finite(as.matrix(out[2:6]))), all(out$SE_mean_raw > 0)
  )

  # 2.4 Confirm pointwise limits and compare means with CSV 14
  m <- out$Mean_raw
  radius <- stats::qnorm(.975) * out$SE_mean_raw
  final <- read.csv(file14)
  cols <- paste0("Profile_", 1:5, "_", LETTERS[1:5])
  printed <- as.vector(t(as.matrix(final[match(tasks, final$Outcome), cols])))
  stopifnot(
    all(abs(out$CI95_lower_raw_pointwise - (m - radius)) < 1e-10),
    all(abs(out$CI95_upper_raw_pointwise - (m + radius)) < 1e-10),
    all(sprintf("%.2f", m) == sub(" .*", "", printed))
  )

  # 2.5 Verify all differences against the outcome-specific reference SD
  stats <- read.csv(scores)
  scale <- stats$sd[match(pairs$Outcome, stats$score)]
  key <- paste(out$Outcome, LETTERS[out$Profile_number])
  means <- setNames(m, key)
  a <- means[paste(pairs$Outcome, pairs$Profile_1)]
  b <- means[paste(pairs$Outcome, pairs$Profile_2)]
  stopifnot(
    all(scale > 0), all(abs(a - b - scale * pairs$difference_z) < 1e-10),
    identical(start, originals())
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Save a single aggregate CSV and a separate private receipt
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Reserve a new local directory without replacing previous exports
  if (!dir.create(dest, mode = "0700", showWarnings = FALSE))
    stop("Could not reserve the output directory.")
  complete <- FALSE
  on.exit(if (!complete) unlink(dest, recursive = TRUE), add = TRUE)
  public <- file.path(dest, "public", "Results", step)
  private <- file.path(dest, "private")
  stopifnot(
    dir.create(public, mode = "0700", recursive = TRUE),
    dir.create(private, mode = "0700")
  )

  # 3.2 Read back every exported value before recording its digest
  name <- "23.Step12_BCH_Means_and_Pointwise_CI.csv"
  output <- file.path(public, name)
  encode(out, output)
  check <- read.csv(output, colClasses = c("character", rep("numeric", 5L)))
  stopifnot(
    identical(names(check), names(out)),
    identical(check$Outcome, as.character(out$Outcome)),
    all(abs(as.matrix(check[2:6]) - as.matrix(out[2:6])) < 1e-12)
  )
  hash <- sha(output)
  rel <- file.path("Results", step, name)
  writeLines(
    paste(hash, rel, sep = "  "), file.path(private, "SHA256SUMS.txt")
  )
  writeLines(c(
    paste("Reference run", run), paste("Reference commit", commit),
    paste("Private RDS SHA-256", start[3L]),
    paste("Previous private receipt verified", file.exists(previous)),
    paste("Export UTC", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    paste("Export SHA-256", hash)
  ), file.path(private, "provenance.txt"))
  complete <- TRUE
  message("PASS: verified 10 BCH mean estimates, SEs and pointwise intervals.")
  message("CSV: ", output)
  message("SHA-256: ", hash)
  message("No file was uploaded. Keep private records on the VM.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. START | Read the saved reporting object on the original EOSC machine
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Accept an optional path to the completed run's results
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Supply only the original results directory.")
root <- if (length(args)) args else "~/AxelF-Full-Run/Results_Job_Crafting"
export_table4(root)
