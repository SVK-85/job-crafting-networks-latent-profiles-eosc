#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                               ┳┓┏┓┏┓┓┏┓ ┏┳┓┏┓                                #
#                               ┣┛┣ ┗┓┃┃┃  ┃ ┗┓                                #
#                               ┛╰┗┛┗┛┗┛┗┛ ┻ ┗┛                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            GitHub inputs and provenance for the EOSC analysis run            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Read and write SHA-256 manifests
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Report input errors and hash each file without R serialization
results_error <- function(...) stop(..., call. = FALSE)
results_hash <- function(path)
  digest::digest(file = path, algo = "sha256", serialize = FALSE)

# 1.2 Reject malformed hashes, unsafe paths and duplicate filenames
read_sums <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  paths <- substring(lines, 67L)
  if (!length(lines) ||
      any(!grepl("^[0-9a-f]{64}  [A-Za-z0-9_][A-Za-z0-9._/-]*$", lines)) ||
      any(grepl("(^|/)[.]{1,2}(/|$)|//", paths)) ||
      anyDuplicated(tolower(paths))) {
    results_error("Invalid or duplicate SHA-256 entry in ", file)
  }
  setNames(substr(lines, 1L, 64L), paths)
}

# 1.3 Separate each digest from its relative path with two spaces
write_sums <- function(sums, file) {
  writeLines(paste(sums, names(sums), sep = "  "), file, useBytes = TRUE)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Verify the source inventory and the original EOSC run
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Check the base manifest and the four additional Step 12 paths
results_config <- function() {
  cfg <- yaml::read_yaml("results-source.yml", eval.expr = FALSE)
  cfg$step12 <- unlist(cfg$step12, use.names = FALSE)
  stopifnot(
    identical(
      cfg$repository, "SVK-85/job-crafting-networks-latent-profiles-eosc"
    ),
    grepl("^[a-f0-9]{40}$", cfg$base_commit),
    identical(results_hash("inventory/github.sha256"), cfg$manifest_sha256),
    length(cfg$step12) == 4L,
    grepl("^[0-9a-f]{40}$", cfg$reporting_commit),
    identical(substr(basename(cfg$step12), 1L, 2L), as.character(20:23)),
    !anyDuplicated(cfg$step12),
    all(grepl(
      paste0(
        "^Results/Step12_LPA_and_Auxiliary_Analyses/",
        "2[0123][.]Step12_[A-Za-z_]+[.]csv$"
      ),
      cfg$step12
    ))
  )
  cfg$base <- read_sums("inventory/github.sha256")
  stopifnot(length(cfg$base) == 127L, !any(cfg$step12 %in% names(cfg$base)))
  cfg
}

# 2.2 Reject missing files, directories, symbolic links and altered bytes
verify_hashes <- function(tree, sums) {
  paths <- file.path(tree, names(sums))
  for (i in seq_along(paths)) {
    f <- paths[[i]]
    if (!file.exists(f) || dir.exists(f) ||
        isTRUE(nzchar(Sys.readlink(f), keepNA = TRUE)) ||
        !identical(results_hash(f), sums[[i]])) {
      results_error("Missing or altered input: ", names(sums)[[i]])
    }
  }
  invisible(TRUE)
}

# 2.3 Require the complete inventory and all 16 steps of the specified run
verify_public <- function(root, sums) {
  cfg <- results_config()
  if (!identical(sums[names(cfg$base)], cfg$base) ||
      !setequal(names(sums), c(names(cfg$base), cfg$step12))) {
    results_error("Source file set differs from the approved inventory.")
  }
  verify_hashes(dirname(root), sums)
  run <- jsonlite::read_json(file.path(root, "provenance", "run_summary.json"))
  if (!identical(run$run, cfg$analysis_run) ||
      !identical(run$code_commit, cfg$analysis_commit) ||
      !identical(run$outcome, "COMPLETED") || run$completed_steps != 16L) {
    results_error("Unrecognized EOSC analysis record.")
  }
  invisible(TRUE)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Retrieve the selected files from a single GitHub commit
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Require a full commit SHA and create a private staging directory
fetch_github <- function(cfg, commit, names, run) {
  if (!grepl("^[0-9a-f]{40}$", commit))
    results_error("Use the full 40-character commit SHA.")
  remote <- paste0("https://github.com/", cfg$repository, ".git")
  repo <- file.path(run, "repo.git")
  tree <- file.path(run, "snapshot")
  if (!dir.create(tree, mode = "0700"))
    results_error("Cannot stage GitHub sources.")

  # 3.2 Disable Git hooks and interactive credential prompts for this fetch
  git <- function(...) {
    x <- processx::run(
      "git",
      c(
        "-c", "credential.helper=", "-c", "core.hooksPath=/dev/null",
        "--git-dir", repo, ...
      ),
      env = c(
        "current", GIT_TERMINAL_PROMPT = "0", GIT_NO_REPLACE_OBJECTS = "1"
      ),
      timeout = 300, error_on_status = FALSE
    )
    if (x$status != 0L)
      results_error("Git acquisition failed. ", trimws(x$stderr))
    trimws(x$stdout)
  }

  # 3.3 Fetch only the requested revision and verify the resolved commit
  message("Fetching ", cfg$repository, " at ", commit, " ...")
  git("init", "--quiet", "--bare")
  git("fetch", "--quiet", "--no-tags", "--depth=1", remote, commit)
  if (!identical(git("rev-parse", "--verify", "FETCH_HEAD^{commit}"), commit)) {
    results_error("GitHub returned an unexpected commit.")
  }

  # 3.4 Match every requested path to a regular file in the Git tree
  entries <- strsplit(
    git("ls-tree", "-r", "--full-tree", commit, "--", names), "\n"
  )[[1L]]
  if (!all(grepl("^100(644|755) blob [0-9a-f]{40}\t", entries)) ||
      !setequal(sub("^.*\t", "", entries), names) ||
      length(entries) != length(names)) {
    results_error(
      "The commit lacks required regular files. Check the Step 12 exports."
    )
  }

  # 3.5 Extract the verified paths without checking out or running scripts
  archive <- file.path(run, "inputs.zip")
  git("archive", "--format=zip", "-o", archive, commit, "--", names)
  members <- utils::unzip(archive, list = TRUE)$Name
  if (!setequal(members[!endsWith(members, "/")], names)) {
    results_error("The exported Git tree is incomplete.")
  }
  utils::unzip(archive, files = names, exdir = tree, overwrite = FALSE)
  unlink(c(archive, repo), recursive = TRUE)
  tree
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Select the published snapshot or an explicit EOSC export
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Verify the public revision and each reporting export in order
lock_path <- "inventory/results-lock.json"
check_extra <- function(extra, cfg) {
  expected <-
    "43b4945f68b7224cc62761beab305f99bb1fcb233860ee74787d989226ec6942"
  if (!identical(names(extra), cfg$step12) ||
      !all(grepl("^[0-9a-f]{64}$", extra)) ||
      !identical(extra[[4L]], expected)) {
    results_error("Check the Step 12 digests for exports 20 through 23.")
  }
}

# 4.2 Read the source lock for a release or an explicit local preview
source_plan <- function(cfg, eosc = "", pin = "") {
  if (nzchar(pin)) {
    if (file.exists(lock_path)) results_error("Source lock already exists.")
    if (!identical(pin, cfg$reporting_commit))
      results_error("The commit does not match the reviewed release.")
    if (!nzchar(eosc)) results_error("Supply both original export folders.")
    root <- normalizePath(path.expand(eosc), mustWork = TRUE)
    first <- file.path(root, "AxelF_EOSC_Step12")
    last <- file.path(root, "AxelF_EOSC_Table4")
    extra <- c(
      staged_exports(first, cfg, cfg$step12[1:3]),
      staged_exports(last, cfg, cfg$step12[4L])
    )
    check_extra(extra, cfg)
    return(list(mode = "pin", commit = pin, extra = extra))
  }
  if (!file.exists(lock_path))
    results_error("Restore inventory/results-lock.json for this release.")
  lock <- jsonlite::read_json(lock_path)
  extra <- unlist(lock$step12_sha256)
  check_extra(extra, cfg)
  stopifnot(
    identical(lock$repository, cfg$repository),
    identical(lock$base_manifest_sha256, cfg$manifest_sha256),
    identical(lock$analysis_run, cfg$analysis_run),
    identical(lock$commit, cfg$reporting_commit)
  )
  plan <- list(mode = "public", commit = lock$commit, extra = extra)

  # 4.3 Local previews replace only files identified by a matching receipt
  if (nzchar(eosc)) {
    root <- normalizePath(path.expand(eosc), winslash = "/", mustWork = TRUE)
    sums <- staged_exports(root, cfg)
    if (!identical(sums, extra[names(sums)]))
      results_error("Local CSV hashes differ from the published release.")
    plan$mode <- "preview"
    plan$vm <- file.path(root, "public")
    plan$local <- names(sums)
  }
  plan
}

# 4.4 Distinguish the two EOSC export directories by their expected paths
staged_exports <- function(root, cfg, paths = NULL) {
  record <- readLines(file.path(root, "private", "provenance.txt"))
  sums <- read_sums(file.path(root, "private", "SHA256SUMS.txt"))
  if (!is.null(paths) && !identical(paths, names(sums)))
    results_error("Unexpected EOSC export paths.")
  expected <- paste("Reference run", cfg$analysis_run)
  if (identical(names(sums), cfg$step12[1:3])) {
    csv <- grep(
      "^Results/(Step10_.*[/]2[.]|Step12_.*[/]).*[.]csv$",
      names(cfg$base), value = TRUE
    )
    stopifnot(length(csv) == 8L)
    expected <- c(
      expected, paste("Public reference commit", cfg$base_commit),
      paste(cfg$base[csv], sub("^Results/", "", csv), sep = "  ")
    )
  } else if (identical(names(sums), cfg$step12[4L])) {
    previous <- "38622a6fb49d5765490e9549ed8bba407e359c92"
    expected <- c(
      expected, paste("Reference commit", previous),
      paste("Export SHA-256", sums[[1L]])
    )
  } else {
    results_error("Expected the Step 12 or the Table 4 export folder.")
  }
  if (!all(expected %in% record))
    results_error("The local receipt does not match the EOSC run.")
  verify_hashes(file.path(root, "public"), sums)
  sums
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 5. Assemble the verified inputs and record a new pin on request
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 5.1 Add the four manuscript figure sources to the same Git fetch
acquire_results <- function(cfg, plan, run) {
  sums <- c(cfg$base, plan$extra)
  preview <- identical(plan$mode, "preview")
  paths <- setdiff(names(sums), plan$local)
  figures <- paper_figures()
  stopifnot(!length(intersect(names(figures), names(sums))))
  paths <- c(paths, names(figures))
  tree <- fetch_github(cfg, plan$commit, paths, run)
  verify_hashes(tree, figures)
  verify_hashes(tree, cfg$base)

  # 5.2 A normal build always obtains every result from the Git snapshot
  if (preview) {
    message("PREVIEW: verified local exports ", paste(
      basename(plan$local), collapse = ", "
    ))
    for (p in plan$local) {
      if (!file.copy(
        file.path(plan$vm, p), file.path(tree, p), overwrite = FALSE
      )) {
        results_error("Cannot stage the Step 12 file ", p)
      }
    }
  }

  # 5.3 Recheck the combined inventory and save the per-run checksums
  root <- file.path(tree, "Results")
  verify_public(root, sums)
  # Keep the input inventory separate from the four manuscript plots.
  write_sums(sums, file.path(run, "inputs.sha256"))
  sums <- c(sums, figures)
  message(
    "Verified ", length(sums), " files (", length(paths),
    " from the pinned Git commit)."
  )
  list(root = root, sums = sums, github_count = length(paths))
}

# 5.4 Write the validated commit and Step 12 digests to a new lock file
record_pin <- function(cfg, plan) {
  stopifnot(identical(plan$mode, "pin"), !file.exists(lock_path))
  lock <- list(
    repository = cfg$repository,
    commit = plan$commit,
    analysis_run = cfg$analysis_run,
    base_manifest_sha256 = cfg$manifest_sha256,
    step12_sha256 = as.list(plan$extra)
  )
  temp <- tempfile("lock-", tmpdir = dirname(lock_path))
  on.exit(unlink(temp))
  jsonlite::write_json(lock, temp, auto_unbox = TRUE, pretty = TRUE)
  if (!file.rename(temp, lock_path))
    results_error("Could not save the validated GitHub lock.")
  message(
    "PASS: verified the published commit. Keep ", lock_path,
    " with the project."
  )
}
