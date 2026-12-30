################################################################################
#####.██╗......█████╗.██╗...██╗███╗...██╗.██████╗██╗..██╗███████╗██████╗..######
#####.██║.....██╔══██╗██║...██║████╗..██║██╔════╝██║..██║██╔════╝██╔══██╗.######
#####.██║.....███████║██║...██║██╔██╗.██║██║.....███████║█████╗..██████╔╝.######
#####.██║.....██╔══██║██║...██║██║╚██╗██║██║.....██╔══██║██╔══╝..██╔══██╗.######
#####.███████╗██║..██║╚██████╔╝██║.╚████║╚██████╗██║..██║███████╗██║..██║.######
#####.╚══════╝╚═╝..╚═╝.╚═════╝.╚═╝..╚═══╝ ╚═════╝╚═╝..╚═╝╚══════╝╚═╝..╚═╝.######
################################################################################
####                Computational reproduction launcher for:                ####
#####      "Psychometric Networks and Latent Profiles of Job Crafting:     #####
######          A Reproducible Data-to-Publication Workflow Using         ######
#######             the European Open Science Cloud EU Node"             #######
################################################################################
#########                      Andrea Svicher, PhD                     #########
################################################################################
###########             info at: andrea.svicher@unifi.it             ###########
################################################################################
############           OSF: https://osf.io/b4hwr/overview           ############
#############        Registration DOI: 10.17605/OSF.IO/B4HWR       #############
################################################################################
# GitHub: https://github.com/SVK-85/job-crafting-networks-latent-profiles-eosc #
# Study workflow: https://www.flexyflow.org                                    #
# Download just this file and use Source in a fresh R session with internet.   #
# Standalone runs fetch verified scripts into a new ~/Job_Crafting_EOSC/ run.  #
# Step 00 can install missing packages. Step 01 retrieves data from Figshare.  #
# Positron: use Source R File. In RStudio, use Source.                         #
# R console: source("LauncheR.R")                                              #
# Terminal: Rscript LauncheR.R (use --check to validate without execution)     #
# Use --local to require a local project without fetching scripts.             #
# For an R-session check, set this option before sourcing the file:            #
# For example, use options("job-crafting-eosc.launcher.args" = "--check").     #
jc_eosc_launcher_main <- local({                                               #
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1. Configure the launcher
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  parse_config <- function(args) {
    # 1.1 Accept known flags and at most one value per named option
    if (!is.character(args) || anyNA(args)) {
      stop("Launcher arguments must be nonmissing strings.", call. = FALSE)
    }
    flags <- c("--help", "--list", "--check", "--pause", "--github", "--local")
    options <- c("--through", "--repo", "--ref")
    keys <- sub("=.*$", "", args)
    valued <- keys %in% options & grepl("=.+$", args)
    if (any(!(args %in% flags | valued)) || anyDuplicated(keys[valued])) {
      stop("Invalid arguments. Use --help for usage.", call. = FALSE)
    }
    value <- function(key, default) {
      at <- match(key, keys)
      if (is.na(at)) default else substring(args[[at]], nchar(key) + 2L)
    }
    # 1.2 Select one mode and validate the requested step range
    modes <- intersect(c("--help", "--list", "--check"), args)
    if (length(modes) > 1L) {
      stop("Use only one of --help, --list, or --check.", call. = FALSE)
    }
    mode <- if (length(modes)) substring(modes, 3L) else "run"
    last <- value("--through", "15")
    if (!grepl("^[0-9]{1,2}$", last) || as.integer(last) > 15L) {
      stop("--through must be between 00 and 15.", call. = FALSE)
    }
    last <- as.integer(last)
    # 1.3 Require an explicit remote source before accepting a GitHub ref
    github <- "--github" %in% args || "--repo" %in% keys
    if (github && "--local" %in% args) {
      stop("Use --local or --github, not both.", call. = FALSE)
    }
    if (!github && "--ref" %in% keys) {
      stop("--ref requires --github or --repo.", call. = FALSE)
    }
    repo <- value("--repo", "SVK-85/job-crafting-networks-latent-profiles-eosc")
    repo <- sub("/$", "", repo)
    repo <- sub("\\.git$", "", repo)
    repo <- sub("^https://github\\.com/", "", repo)
    ref <- value("--ref", "main")
    valid_repo <- grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", repo)
    if (!valid_repo || grepl("(^|/)\\.{1,2}(/|$)", repo)) {
      stop("--repo requires OWNER/REPOSITORY or its GitHub URL.", call. = FALSE)
    }
    valid_ref <- grepl("^[A-Za-z0-9][A-Za-z0-9._/-]*$", ref)
    if (!valid_ref || grepl("(^|/)\\.\\.(/|$)", ref)) {
      stop("Invalid GitHub branch, tag or commit.", call. = FALSE)
    }
    list(
      mode = mode,
      local_only = "--local" %in% args,
      pause = "--pause" %in% args,
      github = github,
      repository = repo,
      ref = ref,
      last = last,
      required = sprintf("%02d_Step.R", 0:last)
    )
  }
  show_help <- function() {
    cat(
      "FlexyFlow computational launcher\n",
      "  Rscript LauncheR.R [options]\n\n",
      "  --list        List detected scripts and flag missing or extra IDs\n",
      "  --check       Check selected scripts without running them\n",
      "  --through=NN  Select steps 00 through NN (00-15, default 15)\n",
      "  --pause       Wait between steps; q or quit stops the run\n",
      "  --local       Require local step scripts, including edits\n",
      "  --github      Fetch or reuse a verified GitHub snapshot\n",
      "  --repo=...    Select GitHub OWNER/REPOSITORY or its URL\n",
      "  --ref=...     Select a branch, tag or commit (default main)\n",
      "  --help        Show usage\n\n",
      "By default, use matching study scripts beside the launcher or\n",
      "download the published steps into a fresh ~/Job_Crafting_EOSC/ run.\n",
      "An explicit local root or --local disables automatic downloads.\n",
      "Set JC_EOSC_PROJECT_ROOT to choose the local or GitHub project root.\n",
      "GitHub otherwise uses the working directory. For private access,\n",
      "set GH_TOKEN or GITHUB_TOKEN. Source the whole file in an R session.\n",
      "For unattended runs, check run_outcome.csv and step_status.csv.\n",
      "A pause cancellation stops the run without a COMPLETED outcome.\n",
      "Inspect abandoned locks and partial outputs before retrying.\n",
      "Examples: Rscript LauncheR.R --check\n",
      "          Rscript LauncheR.R --github --through=02 --check\n",
      sep = ""
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Locate local scripts or retrieve the published study
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.0 Match the analysis scripts to Results/provenance/CODE_SHA256SUMS.txt.
  # The historical launcher remains available at this same analysis commit.
  study_commit <- "1bbc58bfb360a3cdb815aabeb029365cab4ff2ef"
  study_files <- sprintf("%02d_Step.R", 0:15)
  study_hashes <- stats::setNames(c(
    "3a5c3de05cf85eb057ea0dd13c91e073f253b54f7ad973963aa821045984a095",
    "72e921255dac431c34dec3a25b4b84dd5f2609c3e8e9925a1717eaf311e6179e",
    "633a9925fa2cf8022b89d34afd8b47c1eb5a0c127e5c223f2b51f93ea76aa5f6",
    "5c4b0881fa70cd09b87ea0870e889f1666be57e07f0af0313a3230825ee85bfa",
    "0fd8dcbe481bf9e56a4343f62aaf1bbc8b642eef2b49cfa776cec6f1cdb03fc8",
    "530dffd801dce4ab73adcc07e6993f6cb1f4eb675f8e98c77c5e0ab872959ebd",
    "fcc8e23ab104da10d26dc4f21f1843618a3a44953501471793f72408b87f4e3e",
    "aa618da6ba560ac63e8894294150c3475e0f587f107bd43a31f2bb0046e72bf4",
    "74601c32af3b3025d82c856bad6aaade1822310ece25e612057d92ee3b693332",
    "7f493be2caca26e9408b09958200245791d4e339c77a230c3f7163174100bdc3",
    "9b4606a7e7b22b000e119421b55f85555cd850613cae54a0a39d89325c7ead19",
    "c0ff19effa1ebdc129e3060452359b30844786dc57a642a65e973364341011d6",
    "ece7ac10f140a8c68a2e37f04e9e0dd6e175f538f7a679f5a98a77582a296f4a",
    "8a710de1cbbbc5f31bf3c38952492dd80da7b4e21f7e0a1440a024b37973ebcd",
    "cfc7e37c58d9cd64a9d876d4782bce5c72158e6fa2cae60f80653a4953520d46",
    "8700c60edcea371326209e76fbdaf75c0cdf3c17eeb29d1ae7aecf99f6be44fa"
  ), study_files)

  # Use an isolated directory even when Downloads contains unrelated scripts.
  # Never copy a partial local set into the new run or replace earlier results.
  study_source <- function(config) {
    parent <- path.expand("~/Job_Crafting_EOSC")
    dir.create(parent, mode = "0700", recursive = TRUE, showWarnings = FALSE)
    root <- tempfile(
      paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"),
      tmpdir = parent
    )
    if (!dir.create(root, mode = "0700", showWarnings = FALSE)) {
      stop("Cannot create a new run under ", parent, call. = FALSE)
    }
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    repo <- config$repository
    paths <- file.path(root, config$required)
    urls <- paste("https://raw.githubusercontent.com", repo, study_commit,
                  config$required, sep = "/")
    cat("Job Crafting | Downloading the published R scripts from GitHub\n",
        "Repository: ", repo, "\nAnalysis commit: ", study_commit,
        "\nProject directory: ", root, "\n", sep = "")
    # Vectorized libcurl transfers use a public, commit-specific URL per file.
    # Check every byte against the reference before parsing or running code.
    fetch <- function(i) {
      tryCatch(
        suppressWarnings(utils::download.file(
          urls[i], paths[i], method = "libcurl", mode = "wb", quiet = TRUE
        )),
        error = function(e) NULL
      )
    }
    match_study <- function() {
      ok <- file.exists(paths) & !dir.exists(paths)
      if (any(ok)) {
        actual <- hash_files(paths[ok], "sha256")
        ok[ok] <- !is.na(actual) & actual == study_hashes[config$required[ok]]
      }
      ok
    }
    fetch(seq_along(paths))
    for (i in which(!match_study())) fetch(i)
    bad <- which(!match_study())
    if (length(bad)) {
      stop(
        "Download or SHA-256 verification failed for ",
        paste(config$required[bad], collapse = ", "),
        ". No analysis started. Check access to raw.githubusercontent.com.",
        call. = FALSE
      )
    }
    cat("Verified ", length(paths), " scripts (SHA-256).\n", sep = "")
    if (config$mode == "run") {
      cat("Local results: ", file.path(root, "Results_Job_Crafting"),
          "\n", sep = "")
    }
    list(
      project_root = root, directory = root, files = paths,
      repository = paste0("https://github.com/", repo),
      ref = study_commit, commit = study_commit, github = TRUE,
      parsed = FALSE, algorithm = "sha256",
      verified_digests = study_hashes[config$required]
    )
  }

  resolve_source <- function(config, launcher_file) {
    # 2.1 An explicit project root limits discovery and owns GitHub outputs
    configured <- getOption(
      "job-crafting-eosc.project_root",
      Sys.getenv("JC_EOSC_PROJECT_ROOT", unset = "")
    )
    if (
      !is.character(configured) || length(configured) != 1L || is.na(configured)
    ) {
      stop("Project root must be one non-missing string.", call. = FALSE)
    }
    roots <- getwd()
    if (nzchar(configured)) {
      roots <- path.expand(configured)
      if (!dir.exists(roots)) {
        stop("Project root is not a directory: ", roots, call. = FALSE)
      }
    } else if (length(launcher_file)) {
      roots <- c(roots, dirname(launcher_file))
    }
    roots <- unique(normalizePath(roots, winslash = "/", mustWork = TRUE))
    # 2.2 An explicit GitHub request retains the original snapshot behaviour.
    if (config$github) {
      return(github_source(config, roots[[1L]]))
    }
    automatic <- !config$local_only && !nzchar(configured) &&
      config$mode != "list"
    if (automatic && length(launcher_file)) {
      roots <- normalizePath(dirname(launcher_file), winslash = "/")
    }
    # 2.3 Scan each physical directory once, including overlapping roots
    candidates <- do.call(
      rbind,
      lapply(roots, function(root) {
        data.frame(
          root = root,
          path = c(root, file.path(root, c("steps", "code")))
        )
      })
    )
    candidates <- candidates[dir.exists(candidates$path), , drop = FALSE]
    candidates$path <- normalizePath(candidates$path, winslash = "/")
    candidates <- candidates[!duplicated(candidates$path), , drop = FALSE]
    scripts <- lapply(
      candidates$path,
      list.files,
      pattern = "^[0-9]{2}_Step\\.R$",
      full.names = TRUE
    )
    active <- which(lengths(scripts) > 0L)
    if (automatic) {
      for (i in active) {
        local_files <- scripts[[i]]
        if (!setequal(basename(local_files), study_files)) next
        selected <- local_files[match(study_files, basename(local_files))]
        if (any(dir.exists(selected)) || any(file.access(selected, 4L) != 0L)) {
          next
        }
        if (identical(hash_files(selected, "sha256"), unname(study_hashes))) {
          return(list(
            project_root = candidates$root[[i]],
            directory = candidates$path[[i]], files = selected,
            repository = "local files", ref = study_commit,
            commit = study_commit, github = FALSE, parsed = FALSE,
            algorithm = "sha256", verified_digests = study_hashes
          ))
        }
      }
      if (length(active)) {
        cat("Local scripts do not match the complete published set.\n",
            "They will not be used or changed. Use --local for edits.\n",
            sep = "")
      }
      return(study_source(config))
    }
    # 2.4 Reject competing directories even when only one set is complete
    if (length(active) > 1L) {
      stop(
        "Step scripts were found in multiple directories:\n  ",
        paste(candidates$path[active], collapse = "\n  "),
        "\nSet job-crafting-eosc.project_root and keep one local script set.",
        call. = FALSE
      )
    }
    index <- if (length(active)) active[[1L]] else 1L
    list(
      project_root = candidates$root[[index]],
      directory = candidates$path[[index]],
      files = scripts[[index]],
      repository = "local files",
      ref = "not applicable",
      commit = "not available",
      github = FALSE,
      parsed = FALSE,
      algorithm = NULL,
      verified_digests = NULL
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Acquire and verify a commit-pinned GitHub snapshot
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Prefer native SHA-256 and support MD5 columns in legacy manifests
  hash_files <- function(files, algorithm) {
    if (algorithm == "md5") {
      return(unname(tools::md5sum(files)))
    }
    if (!identical(algorithm, "sha256")) {
      stop("Unknown file digest algorithm: ", algorithm, call. = FALSE)
    }
    if ("sha256sum" %in% getNamespaceExports("tools")) {
      return(unname(tools::sha256sum(files)))
    }
    if (!requireNamespace("digest", quietly = TRUE)) {
      stop("SHA-256 requires R >= 4.5 or the digest package.", call. = FALSE)
    }
    vapply(
      files,
      digest::digest,
      character(1),
      algo = "sha256",
      serialize = FALSE,
      file = TRUE,
      USE.NAMES = FALSE
    )
  }
  verify_snapshot <- function(cache, config, commit) {
    # 3.2 A cached range must contain exactly the requested numbered scripts
    files <- file.path(cache, config$required)
    observed <- list.files(cache, pattern = "^[0-9]{2}_Step\\.R$")
    sizes <- file.size(files)
    if (
      !setequal(observed, config$required) ||
        any(dir.exists(files)) ||
        anyNA(sizes) ||
        any(sizes <= 0)
    ) {
      stop("Invalid script set in the GitHub cache.", call. = FALSE)
    }
    # 3.3 Read identifiers as text and require one manifest row per filename
    path <- file.path(cache, "source_manifest.csv")
    if (!file.exists(path) || dir.exists(path)) {
      stop("The GitHub cache manifest is missing.", call. = FALSE)
    }
    manifest <- tryCatch(
      utils::read.csv(
        path,
        colClasses = "character",
        check.names = FALSE,
        row.names = NULL,
        fill = FALSE
      ),
      error = function(e) {
        stop(
          "Cannot read the cache manifest: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
    fields <- c("repository", "requested_ref", "commit_sha", "script")
    algorithms <- intersect(c("sha256", "md5"), names(manifest))
    if (
      !length(algorithms) ||
        anyDuplicated(names(manifest)) ||
        !setequal(names(manifest), c(fields, algorithms)) ||
        nrow(manifest) != length(config$required) ||
        !setequal(manifest$script, config$required)
    ) {
      stop("Invalid cache manifest columns or script set.", call. = FALSE)
    }
    # 3.4 Ref aliases may share a cache only for the same repository and commit
    same_repo <- tolower(manifest$repository) == tolower(config$repository)
    if (
      !isTRUE(all(same_repo)) ||
        !isTRUE(all(tolower(manifest$commit_sha) == commit))
    ) {
      stop("Cache manifest repository or commit mismatch.", call. = FALSE)
    }
    # 3.5 Verify every recorded digest and retain the strongest for execution
    order <- match(config$required, manifest$script)
    manifest <- manifest[order, , drop = FALSE]
    for (algorithm in algorithms) {
      recorded <- tolower(manifest[[algorithm]])
      actual <- hash_files(files, algorithm)
      mismatch <- is.na(recorded) | is.na(actual) | recorded != actual
      if (any(mismatch)) {
        stop(
          "Cache manifest ",
          algorithm,
          " mismatch for ",
          paste(config$required[mismatch], collapse = ", "),
          call. = FALSE
        )
      }
    }
    algorithm <- algorithms[[1L]]
    list(
      algorithm = algorithm,
      verified_digests = stats::setNames(
        tolower(manifest[[algorithm]]),
        config$required
      )
    )
  }
  github_source <- function(config, project_root) {
    # 3.6 Use one repository endpoint with optional token authentication
    api <- paste0("https://api.github.com/repos/", config$repository)
    headers <- c(
      `X-GitHub-Api-Version` = "2022-11-28",
      `User-Agent` = "JC-EOSC-Step-Launcher"
    )
    token <- Sys.getenv("GH_TOKEN")
    if (!nzchar(token)) {
      token <- Sys.getenv("GITHUB_TOKEN")
    }
    if (nzchar(token)) {
      headers["Authorization"] <- paste("Bearer", token)
    }
    download <- function(endpoint, destination, type) {
      status <- tryCatch(
        suppressWarnings(utils::download.file(
          paste0(api, endpoint),
          destination,
          method = "libcurl",
          mode = "wb",
          headers = c(headers, Accept = type),
          quiet = TRUE
        )),
        error = function(e) NA_integer_
      )
      if (!isTRUE(status == 0L) || !isTRUE(file.size(destination) > 0)) {
        stop("GitHub download failed: ", endpoint, call. = FALSE)
      }
    }
    # 3.7 Resolve a named ref once and pin every content request to that commit
    if (grepl("^[0-9a-fA-F]{40}$", config$ref)) {
      commit <- tolower(config$ref)
    } else {
      response <- tempfile("jc_commit_")
      on.exit(unlink(response), add = TRUE)
      download(
        paste0("/commits/", utils::URLencode(config$ref, reserved = TRUE)),
        response,
        "application/vnd.github.sha"
      )
      commit <- trimws(paste(readLines(response, warn = FALSE), collapse = ""))
    }
    if (!grepl("^[0-9a-f]{40}$", commit)) {
      stop("GitHub returned an invalid commit identifier.", call. = FALSE)
    }
    parent <- file.path(project_root, ".jc_sources")
    if (!dir.exists(parent)) {
      dir.create(parent, recursive = TRUE, showWarnings = FALSE)
      if (!dir.exists(parent)) {
        stop("Cannot create the GitHub cache directory.", call. = FALSE)
      }
    }
    cache <- file.path(parent, sprintf("%s_through_%02d", commit, config$last))
    files <- file.path(cache, config$required)
    published <- FALSE
    # 3.8 Prepare and parse a complete snapshot before publishing it
    if (!file.exists(cache)) {
      stage <- tempfile("download_", tmpdir = parent)
      if (!dir.create(stage, showWarnings = FALSE)) {
        stop("Cannot create the GitHub staging directory.", call. = FALSE)
      }
      on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)
      staged <- file.path(stage, config$required)
      for (i in seq_along(staged)) {
        download(
          paste0("/contents/", config$required[i], "?ref=", commit),
          staged[i],
          "application/vnd.github.raw+json"
        )
        parse(file = staged[i], keep.source = FALSE)
      }
      manifest <- data.frame(
        repository = config$repository,
        requested_ref = config$ref,
        commit_sha = commit,
        script = config$required,
        md5 = hash_files(staged, "md5"),
        sha256 = hash_files(staged, "sha256")
      )
      if (anyNA(manifest$sha256) || anyNA(manifest$md5)) {
        stop("Cannot hash the staged GitHub scripts.", call. = FALSE)
      }
      utils::write.csv(
        manifest,
        file.path(stage, "source_manifest.csv"),
        row.names = FALSE,
        na = ""
      )
      # 3.9 If another process publishes first, validate the winning snapshot
      published <- !file.exists(cache) &&
        suppressWarnings(file.rename(stage, cache))
      if (published) {
        integrity <- list(
          algorithm = "sha256",
          verified_digests = stats::setNames(manifest$sha256, config$required)
        )
      } else if (!dir.exists(cache)) {
        stop("Cannot publish the GitHub snapshot.", call. = FALSE)
      }
    }
    if (!published) {
      integrity <- verify_snapshot(cache, config, commit)
    }
    c(
      list(
        project_root = project_root,
        directory = cache,
        files = files,
        repository = paste0("https://github.com/", config$repository),
        ref = config$ref,
        commit = commit,
        github = TRUE,
        parsed = published
      ),
      integrity
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Build and validate the step plan
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  prepare_plan <- function(config, source) {
    # 4.1 Distinguish missing requested scripts from out-of-workflow IDs
    filenames <- basename(source$files)
    ids <- as.integer(sub("_Step\\.R$", "", filenames))
    missing <- setdiff(config$required, filenames)
    extra <- filenames[!ids %in% 0:15]
    directories <- filenames[dir.exists(source$files)]
    issues <- c(
      if (length(directories)) {
        paste(
          "Step paths are directories:",
          paste(directories, collapse = ", ")
        )
      },
      if (length(missing)) {
        paste("Missing required steps:", paste(missing, collapse = ", "))
      },
      if (length(extra)) {
        paste("Unexpected numbered steps:", paste(extra, collapse = ", "))
      }
    )
    selected <- match(config$required, filenames)
    if (config$mode != "list" || source$github) {
      if (length(issues) || anyDuplicated(ids)) {
        stop(
          paste(
            c(
              issues,
              "Check the root or select GitHub explicitly with --github."
            ),
            collapse = "\n"
          ),
          call. = FALSE
        )
      }
      # 4.2 Record selected script digests for verification before execution
      if (config$mode == "run") {
        if (!is.null(source$verified_digests)) {
          algorithm <- source$algorithm
          digests <- source$verified_digests[config$required]
        } else {
          has_sha <- "sha256sum" %in%
            getNamespaceExports("tools") ||
            requireNamespace("digest", quietly = TRUE)
          algorithm <- if (has_sha) "sha256" else "md5"
          digests <- stats::setNames(
            hash_files(source$files[selected], algorithm),
            config$required
          )
        }
        if (anyNA(digests)) {
          stop("Unable to hash selected scripts.", call. = FALSE)
        }
      }
      # 4.3 Verify syntax before executing a step or listing a remote cache
      for (i in selected) {
        if (!source$parsed) {
          parse(file = source$files[[i]], keep.source = FALSE)
        }
        if (config$mode == "check") cat(sprintf("  OK  %s\n", filenames[i]))
      }
    }
    if (config$mode %in% c("list", "check")) {
      cat("Source: ", source$repository, "\n", sep = "")
      cat("Requested ref: ", source$ref, "\n", sep = "")
      cat("Resolved commit: ", source$commit, "\n", sep = "")
      if (config$mode == "list") {
        cat(sprintf("Detected steps in %s:\n", source$directory))
        for (i in seq_along(ids)) {
          cat(sprintf("  %02d  %s\n", ids[i], filenames[i]))
        }
        if (length(issues)) cat(issues, sep = "\n")
      } else {
        cat("Syntax validation completed. No analysis was run.\n")
      }
      return(NULL)
    }
    list(
      source = source,
      files = source$files,
      ids = ids,
      selected = selected,
      algorithm = algorithm,
      digests = digests
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5. Reserve the project and record run provenance
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.1 Reserve one execution per project and identify the lock owner
  reserve_run <- function(root) {
    logs <- file.path(root, "logs")
    dir.create(logs, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(logs)) {
      stop("Cannot create the project log directory: ", logs, call. = FALSE)
    }
    lock <- file.path(logs, ".launcher-lock")
    if (!dir.create(lock, showWarnings = FALSE)) {
      if (dir.exists(lock)) {
        stop(
          "Project execution lock exists: ",
          lock,
          ". Inspect the owner and remove the lock only after its run ends.",
          call. = FALSE
        )
      }
      stop("Cannot create the project execution lock: ", lock, call. = FALSE)
    }
    ready <- FALSE
    on.exit(if (!ready) unlink(lock, recursive = TRUE))
    owner <- tempfile("owner_", tmpdir = lock)
    writeLines(
      c(paste("Host:", Sys.info()[["nodename"]]), paste("PID:", Sys.getpid())),
      owner
    )
    # 5.2 Keep earlier logs if this process starts twice in the same second
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S", tz = "UTC")
    stem <- file.path(logs, paste0("run_", stamp, "_", Sys.getpid()))
    directory <- stem
    suffix <- 0L
    while (!dir.create(directory, showWarnings = FALSE)) {
      if (!file.exists(directory)) {
        stop("Cannot create the run log directory: ", directory, call. = FALSE)
      }
      suffix <- suffix + 1L
      directory <- paste0(stem, "_", suffix)
    }
    cat("Run:", directory, "\n", file = owner, append = TRUE)
    ready <- TRUE
    list(directory = directory, lock = lock, owner = owner)
  }
  # 5.3 Record Git HEAD as context and digests for the selected scripts
  write_metadata <- function(plan, config, directory) {
    origin <- plan$source
    git_sha <- origin$commit
    if (!origin$github) {
      local_sha <- tryCatch(
        suppressWarnings(system2(
          "git",
          c("-C", shQuote(origin$directory), "rev-parse", "--short=12", "HEAD"),
          stdout = TRUE,
          stderr = FALSE
        )),
        error = function(e) character()
      )
      git_sha <- if (
        length(local_sha) == 1L && is.null(attr(local_sha, "status"))
      ) {
        local_sha
      } else {
        "not available"
      }
    }
    metadata <- c(
      paste("Start:", utc_now()),
      paste("Git commit:", git_sha),
      paste("R version:", R.version.string),
      paste("Project root:", origin$project_root),
      paste("Source repository:", origin$repository),
      paste("Requested ref:", origin$ref),
      paste("Resolved commit:", origin$commit),
      paste("Step directory:", origin$directory),
      paste("Selected steps: 00 through", sprintf("%02d", config$last)),
      paste0(
        "Script ",
        plan$algorithm,
        ": ",
        names(plan$digests),
        " ",
        unname(plan$digests)
      )
    )
    writeLines(metadata, file.path(directory, "run_metadata.txt"))
    git_sha
  }
  utc_now <- function(time = Sys.time()) {
    format(time, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  }
  # 5.4 Publish status and run evidence by same-directory replacement
  publish_csv <- function(report, path) {
    staged <- tempfile(".launcher_", tmpdir = dirname(path))
    on.exit(unlink(staged))
    utils::write.csv(report, staged, row.names = FALSE, na = "")
    if (!file.rename(staged, path)) {
      stop("Cannot publish run record: ", path, call. = FALSE)
    }
  }
  register_run <- function(run, last) {
    channel <- Sys.getenv("FLEXYFLOW_SUPERVISION_DIR")
    token <- Sys.getenv("FLEXYFLOW_RUN_TOKEN")
    if (nzchar(channel) || nzchar(token)) {
      if (!dir.exists(channel) || !grepl("^[0-9a-f]{32}$", token)) {
        stop("Invalid supervisor registration.", call. = FALSE)
      }
      reservation <- file.path(channel, "reservation.csv")
      if (file.exists(reservation)) {
        stop("Supervisor registration already exists.", call. = FALSE)
      }
    } else {
      token <- basename(run$owner)
    }
    identity <- data.frame(
      token = token,
      pid = Sys.getpid(),
      run_directory = run$directory,
      through = sprintf("%02d", last)
    )
    if (nzchar(channel)) {
      publish_csv(identity, reservation)
    }
    identity
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6. Execute selected steps and finalize their status
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  fail_incomplete_exit <- function(state) {
    if (isTRUE(state$armed)) {
      state$armed <- FALSE
      try(
        cat("R exited during workflow execution.\n", file = stderr()),
        silent = TRUE
      )
      base::quit(save = "no", status = 1L, runLast = FALSE)
    }
  }
  execute_plan <- function(plan, config) {
    # 6.1 Guard early batch exits and release owned resources on normal unwind
    root <- plan$source$project_root
    original_directory <- getwd()
    run <- NULL
    exit_state <- new.env(parent = emptyenv())
    exit_state$armed <- TRUE
    on.exit({
      exit_state$armed <- FALSE
      if (!is.null(run) && file.exists(run$owner)) {
        unlink(run$lock, recursive = TRUE)
      }
      setwd(original_directory)
    })
    if (!interactive()) {
      reg.finalizer(exit_state, fail_incomplete_exit, TRUE)
    }
    suspendInterrupts(run <- reserve_run(root))
    run_identity <- register_run(run, config$last)
    report_path <- file.path(run$directory, "step_status.csv")
    git_sha <- write_metadata(plan, config, run$directory)
    selected <- plan$selected
    scripts <- basename(plan$files)
    report <- data.frame(
      step = plan$ids,
      script = scripts,
      status = ifelse(
        seq_along(scripts) %in% selected,
        "PENDING",
        "NOT_SELECTED"
      ),
      duration_sec = NA_real_,
      started_utc = "",
      finished_utc = "",
      stringsAsFactors = FALSE
    )
    publish_csv(report, report_path)
    colored <- function(x, code) {
      if (
        nzchar(Sys.getenv("NO_COLOR")) || Sys.getenv("TERM") %in% c("", "dumb")
      ) {
        return(x)
      }
      paste0("\033[", code, "m", x, "\033[0m")
    }
    cat(colored("\nJC-EOSC | R ANALYSIS LAUNCHER\n", "1;36"))
    cat("Repository commit: ", git_sha, "\n", sep = "")
    cat("Source: ", plan$source$repository, "\n", sep = "")
    cat("Host: ", Sys.info()[["nodename"]], "\n", sep = "")
    cat("R version: ", as.character(getRversion()), "\n", sep = "")
    total <- length(selected)
    cat(sprintf("Steps selected: %d / %d\n", total, length(scripts)))
    cat("Run record: ", run$directory, "\n", sep = "")
    # 6.2 Share one workspace and treat ordinary step exit requests as errors
    controls <- new.env(parent = globalenv())
    controls$quit <- function(...) {
      exit_state$step_exit_requested <- TRUE
      stop("Workflow step requested process exit.", call. = FALSE)
    }
    controls$q <- controls$quit
    workspace <- new.env(parent = controls)
    run_start <- Sys.time()
    active <- NA_integer_
    user_quit <- FALSE
    problem <- tryCatch(
      {
        input <- stdin()
        if (config$pause && !interactive() && total > 1L) {
          input <- file("stdin", open = "r")
          on.exit(try(close(input), silent = TRUE), add = TRUE)
        }
        for (position in seq_along(selected)) {
          i <- selected[[position]]
          setwd(root)
          cat(colored(
            sprintf(
              "\n>> STEP %02d (%d/%d): %s\n",
              plan$ids[i],
              position,
              total,
              scripts[i]
            ),
            "1;34"
          ))
          started <- Sys.time()
          active <- i
          report$status[i] <- "RUNNING"
          report$started_utc[i] <- utc_now(started)
          publish_csv(report, report_path)
          # 6.3 Reject a changed input immediately before sourcing its step
          observed <- unname(hash_files(plan$files[i], plan$algorithm))
          if (!identical(observed, unname(plan$digests[scripts[i]]))) {
            stop("Script changed after preflight: ", scripts[i], call. = FALSE)
          }
          source(plan$files[i], local = workspace, echo = FALSE, chdir = FALSE)
          if (isTRUE(exit_state$step_exit_requested)) {
            stop("Workflow step requested process exit.", call. = FALSE)
          }
          finished <- Sys.time()
          report$finished_utc[i] <- utc_now(finished)
          report$duration_sec[i] <- round(
            as.numeric(difftime(finished, started, units = "secs")),
            2L
          )
          report$status[i] <- "COMPLETED"
          active <- NA_integer_
          publish_csv(report, report_path)
          filled <- as.integer(round(24L * position / total))
          bar <- paste0(
            "[",
            strrep("#", filled),
            strrep("-", 24L - filled),
            "]"
          )
          cat(colored(
            sprintf(
              "OK %s %d/%d | %.2f s\n",
              bar,
              position,
              total,
              report$duration_sec[i]
            ),
            "1;32"
          ))
          # 6.4 Read one pause response between consecutive selected steps
          if (config$pause && position < total) {
            cat("Press ENTER to continue (q + ENTER to stop): ")
            answer <- readLines(input, n = 1L, warn = FALSE)
            if (!length(answer)) {
              stop("No stdin available for --pause.", call. = FALSE)
            }
            if (tolower(trimws(answer)) %in% c("q", "quit")) {
              user_quit <- TRUE
              break
            }
          }
        }
        NULL
      },
      interrupt = identity,
      error = identity
    )
    # 6.5 Preserve the primary error and certify only a finalized run
    detail <- if (inherits(problem, "interrupt")) {
      "Interrupted by user."
    } else if (!is.null(problem)) {
      conditionMessage(problem)
    }
    write_record <- function(filename, action) {
      failure <- function(e) paste0(filename, ": ", conditionMessage(e))
      tryCatch(
        {
          force(action)
          character(0)
        },
        error = failure,
        warning = failure
      )
    }
    report_failures <- suspendInterrupts({
      if (!is.na(active)) {
        finished <- Sys.time()
        report$status[active] <- if (inherits(problem, "interrupt")) {
          "INTERRUPTED"
        } else {
          "FAILED"
        }
        report$duration_sec[active] <- round(
          as.numeric(difftime(finished, started, units = "secs")),
          2L
        )
        report$finished_utc[active] <- utc_now(finished)
      }
      report$status[report$status == "PENDING"] <- "NOT_RUN"
      c(
        if (!is.null(problem) || user_quit) {
          write_record("step_status.csv", publish_csv(report, report_path))
        },
        if (!is.na(active)) {
          error_file <- sprintf("Step_%02d_Error.txt", plan$ids[active])
          write_record(
            error_file,
            writeLines(detail, file.path(run$directory, error_file))
          )
        },
        write_record(
          "sessionInfo.txt",
          writeLines(
            utils::capture.output(utils::sessionInfo()),
            file.path(run$directory, "sessionInfo.txt")
          )
        )
      )
    })
    if (!is.na(active)) {
      message(sprintf(
        "%s STEP %02d: %s",
        report$status[active],
        plan$ids[active],
        detail
      ))
      message("Report: ", report_path)
    }
    if (length(report_failures)) {
      issues <- paste(
        c("Run reporting failed:", report_failures),
        collapse = "\n"
      )
      if (is.null(problem)) {
        stop(issues, call. = FALSE)
      }
      message(issues)
    }
    if (!is.null(problem)) {
      stop(problem)
    }
    if (!user_quit && !all(report$status[selected] == "COMPLETED")) {
      stop("Selected steps did not complete.", call. = FALSE)
    }
    run_identity$outcome <- if (user_quit) "STOPPED" else "COMPLETED"
    publish_csv(run_identity, file.path(run$directory, "run_outcome.csv"))
    if (user_quit) {
      cat("Pipeline interrupted at user request.\n")
    } else {
      elapsed <- as.numeric(difftime(Sys.time(), run_start, units = "secs"))
      cat(colored("\nPIPELINE COMPLETED SUCCESSFULLY\n", "1;32"))
      cat(sprintf("Elapsed: %.2f seconds\n", elapsed))
      cat("Step status: ", report_path, "\n", sep = "")
      cat("Git commit: ", git_sha, "\n", sep = "")
    }
    invisible(report)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7. Coordinate the launcher
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.1 Capture the saved file's path while its source frame is active
  locate_launcher <- function() {
    for (frame in rev(sys.frames())) {
      path <- frame$ofile
      if (!is.character(path) || length(path) != 1L || is.na(path)) {
        next
      }
      if (!nzchar(path)) {
        next
      }
      path <- path.expand(path)
      absolute <- startsWith(path, "/") ||
        startsWith(path, "\\\\") ||
        grepl("^[A-Za-z]:[/\\\\]", path)
      if (!absolute && is.character(frame$owd) && length(frame$owd) == 1L) {
        path <- file.path(frame$owd, path)
      }
      if (file.exists(path) && !dir.exists(path)) {
        return(normalizePath(path, winslash = "/", mustWork = TRUE))
      }
    }
    argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(argument)) {
      path <- sub("^--file=", "", argument[[1L]])
      path <- gsub("~+~", " ", path, fixed = TRUE)
      if (file.exists(path) && !dir.exists(path)) {
        return(normalizePath(path, winslash = "/", mustWork = TRUE))
      }
    }
    character(0)
  }
  launcher_path <- locate_launcher()
  function(launcher_file_hint = character(0), args = NULL) {
    # 7.2 Prefer explicit arguments, then batch arguments, then the R option
    if (is.null(args)) {
      batch <- commandArgs(trailingOnly = TRUE)
      args <- if (!interactive() && length(batch)) {
        batch
      } else {
        getOption("job-crafting-eosc.launcher.args", character(0))
      }
    }
    config <- parse_config(args)
    if (config$mode == "help") {
      show_help()
      return(invisible(NULL))
    }
    # 7.3 Resolve one source and finish preflight before creating run logs
    path <- launcher_path
    if (length(launcher_file_hint)) {
      if (
        !is.character(launcher_file_hint) ||
          length(launcher_file_hint) != 1L ||
          is.na(launcher_file_hint) ||
          !file.exists(launcher_file_hint) ||
          dir.exists(launcher_file_hint)
      ) {
        stop("Invalid launcher_file_hint.", call. = FALSE)
      }
      path <- normalizePath(launcher_file_hint, winslash = "/", mustWork = TRUE)
    }
    source <- resolve_source(config, path)
    plan <- prepare_plan(config, source)
    if (is.null(plan)) {
      return(invisible(NULL))
    }
    invisible(execute_plan(plan, config))
  }
})

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 8. START | Run the launcher
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 8.1 Run the saved file after the driver and its helpers are defined
jc_eosc_launcher_main()
