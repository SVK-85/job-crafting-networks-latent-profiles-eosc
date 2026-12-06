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
# Study workflow: [https://www.flexyflow.org](https://www.flexyflow.org)       #
# START loads the driver from the saved launcher and passes it the file path   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 0. START | Run the launcher
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# Save this file before execution.
# Positron: use Source R File to run the saved launcher.
# RStudio: click Source to execute the complete script.
# Both IDEs: select the entire START block and run the selection.
# R console: source("LauncheR_START.R")
# Terminal: Rscript LauncheR_START.R
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
(function() {
  # 0.1 Set an explicit launcher path or leave it empty for discovery
  launcher_path <- ""
  # 0.2 Search source paths in call frames, starting with the newest frame
  source_paths <- unlist(
    lapply(rev(sys.frames()), function(frame) {
      candidate <- frame$ofile
      if (
        !is.character(candidate) ||
          length(candidate) != 1L ||
          is.na(candidate) ||
          !nzchar(candidate)
      ) {
        return(character(0))
      }
      candidate <- path.expand(candidate)
      if (file.exists(candidate) && !dir.exists(candidate)) {
        return(candidate)
      }
      # 0.3 Retry the path relative to the source frame's original directory
      previous_directory <- frame$owd
      if (
        is.character(previous_directory) &&
          length(previous_directory) == 1L &&
          !is.na(previous_directory) &&
          nzchar(previous_directory)
      ) {
        candidate <- file.path(previous_directory, candidate)
        if (file.exists(candidate) && !dir.exists(candidate)) return(candidate)
      }
      character(0)
    }),
    use.names = FALSE
  )
  # 0.4 Decode spaces in the Rscript --file argument
  script_flags <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  script_paths <- if (length(script_flags)) {
    gsub("~+~", " ", sub("^--file=", "", script_flags[[1L]]), fixed = TRUE)
  } else {
    character(0)
  }
  # 0.5 Prefer the explicit file, then source-frame files, then the Rscript file
  candidates <- c(launcher_path, source_paths, script_paths)
  candidates <- path.expand(candidates[nzchar(candidates)])
  candidates <- candidates[file.exists(candidates) & !dir.exists(candidates)]
  # 0.6 Try the rstudioapi editor path if interactive discovery finds no file
  if (
    !length(candidates) &&
      interactive() &&
      requireNamespace("rstudioapi", quietly = TRUE)
  ) {
    editor_path <- tryCatch(
      {
        if (rstudioapi::isAvailable()) {
          rstudioapi::getSourceEditorContext()$path
        } else {
          ""
        }
      },
      error = function(e) ""
    )
    if (
      is.character(editor_path) &&
        length(editor_path) == 1L &&
        !is.na(editor_path) &&
        nzchar(editor_path) &&
        file.exists(editor_path) &&
        !dir.exists(editor_path)
    ) {
      candidates <- editor_path
    }
  }
  # 0.7 If discovery fails, prompt interactively or stop in batch mode
  if (!length(candidates)) {
    if (!interactive()) {
      stop(
        "Cannot locate this launcher. Run Rscript with its saved file path.",
        call. = FALSE
      )
    }
    message("Select this saved LauncheR_START.R file to start the workflow.")
    candidates <- file.choose()
  }
  # 0.8 Normalize the selected path and parse the saved launcher
  launcher_path <- normalizePath(
    candidates[[1L]],
    winslash = "/",
    mustWork = TRUE
  )
  expressions <- parse(
    file = launcher_path,
    encoding = "UTF-8",
    keep.source = FALSE
  )
  # 0.9 Require one top-level definition of jc_eosc_launcher_main
  main_definition <- which(vapply(
    expressions,
    function(expr) {
      is.call(expr) &&
        length(expr) == 3L &&
        identical(expr[[1L]], as.name("<-")) &&
        identical(expr[[2L]], as.name("jc_eosc_launcher_main")) &&
        is.call(expr[[3L]]) &&
        identical(expr[[3L]][[1L]], as.name("function"))
    },
    logical(1)
  ))
  if (length(main_definition) != 1L) {
    stop(
      base::paste0(
        "Select the complete saved LauncheR_START.R file",
        " containing the launcher."
      ),
      call. = FALSE
    )
  }
  # 0.10 Load only the driver definition in a child of the global environment
  launcher_environment <- new.env(parent = globalenv())
  eval(expressions[[main_definition]], envir = launcher_environment)
  # 0.11 Require the driver to declare the launcher_file_hint argument
  if (
    !"launcher_file_hint" %in%
      names(formals(launcher_environment$jc_eosc_launcher_main))
  ) {
    stop(
      "The selected file is an older launcher. Select LauncheR_START.R.",
      call. = FALSE
    )
  }
  # 0.12 Pass explicit batch arguments to the driver unchanged
  cli_args <- commandArgs(trailingOnly = TRUE)
  if (!interactive() && length(cli_args)) {
    run_args <- cli_args
  } else {
    # 0.13 Keep source options and request steps 00 through 15 without pauses
    run_args <- as.character(getOption(
      "job-crafting-eosc.launcher.args",
      character(0)
    ))
    run_args <- run_args[
      !run_args %in% c("--help", "--list", "--check", "--pause") &
        !grepl("^--through=", run_args)
    ]
    run_args <- c(run_args, "--through=15")
  }
  # 0.14 Set the launcher option for this call and restore it on exit
  previous_options <- options("job-crafting-eosc.launcher.args" = run_args)
  on.exit(options(previous_options), add = TRUE)
  message("START | ", basename(launcher_path))
  launcher_environment$jc_eosc_launcher_main(launcher_file_hint = launcher_path)
})()
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
jc_eosc_launcher_main <- function(launcher_file_hint = character(0)) {

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1. Read and validate launcher arguments
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.1 Prefer configured launcher arguments to trailing command-line arguments
  args <- as.character(getOption(
    "job-crafting-eosc.launcher.args",
    commandArgs(trailingOnly = TRUE)
  ))
  help <- "--help" %in% args
  show_list <- "--list" %in% args
  check_only <- "--check" %in% args
  pause <- "--pause" %in% args
  github_mode <- "--github" %in% args
  github_mode_automatic <- FALSE
  through <- grep("^--through=[0-9]{1,2}$", args, value = TRUE)
  repository_arg <- grep("^--repo=.+$", args, value = TRUE)
  ref_arg <- grep("^--ref=.+$", args, value = TRUE)
  # 1.2 Reject unknown arguments and repeated options that take a value
  known <- args %in%
    c(
      "--help",
      "--list",
      "--check",
      "--pause",
      "--github",
      through,
      repository_arg,
      ref_arg
    )
  if (
    length(through) > 1L ||
      length(repository_arg) > 1L ||
      length(ref_arg) > 1L ||
      any(!known)
  ) {
    stop("Invalid arguments. Use --help for usage.", call. = FALSE)
  }
  # 1.3 Enable GitHub mode when a repository is specified explicitly
  github_mode <- github_mode || length(repository_arg) == 1L
  # 1.4 Normalize the requested or default GitHub repository identifier
  repository <- if (length(repository_arg)) {
    sub("^--repo=", "", repository_arg[[1L]])
  } else {
    "SVK-85/job-crafting-networks-latent-profiles-eosc"
  }
  repository <- sub("/$", "", repository)
  repository <- sub("\\.git$", "", repository)
  repository <- sub("^https://github\\.com/", "", repository)
  # 1.5 Use the requested GitHub reference, defaulting to main
  repository_ref <- if (length(ref_arg)) {
    sub("^--ref=", "", ref_arg[[1L]])
  } else {
    "main"
  }
  # 1.6 Check GitHub repository and ref syntax and require GitHub mode for --ref
  if (length(ref_arg) && !github_mode) {
    stop("--ref requires --github or --repo.", call. = FALSE)
  }
  if (
    github_mode &&
      !grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", repository)
  ) {
    stop(
      "--repo must be OWNER/REPOSITORY or a GitHub repository URL.",
      call. = FALSE
    )
  }
  if (
    github_mode &&
      (!grepl("^[A-Za-z0-9][A-Za-z0-9._/-]*$", repository_ref) ||
        grepl("(^|/)\\.\\.(/|$)", repository_ref))
  ) {
    stop("--ref is not a valid GitHub branch, tag, or commit.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Select the requested step range and handle help
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Validate the upper step limit against the workflow range 00 through 15
  default_final_id <- 15L
  workflow_ids <- 0:default_final_id
  final_id <- if (length(through)) {
    as.integer(sub("^--through=", "", through[[1L]]))
  } else {
    default_final_id
  }
  if (!final_id %in% workflow_ids) {
    stop("--through must be between 00 and 15.", call. = FALSE)
  }
  # 2.2 Derive the required script filenames from step 00 through the limit
  required_ids <- 0:final_id
  required_files <- sprintf("%02d_Step.R", required_ids)
  # 2.3 Allow at most one of --help, --list, and --check
  exclusive_modes <- sum(c(help, show_list, check_only))
  if (exclusive_modes > 1L) {
    stop("Use only one of --help, --list, or --check.", call. = FALSE)
  }
  # 2.4 Print usage and return before script discovery
  if (help) {
    cat("JC-EOSC - Step Launcher\n\n")
    cat("  --list        Show the detected requested steps\n")
    cat("  --check       Parse all selected steps without running them\n")
    cat(
      "  --through=NN  Download, check, or run through Step NN",
      " (default: 15; allowed: 00-15)\n",
      sep = ""
    )
    cat("  --pause       Wait for ENTER between executed steps\n")
    cat("  --github      Download the default GitHub repository snapshot\n")
    cat("  --repo=...    Use OWNER/REPOSITORY or its GitHub URL\n")
    cat("  --ref=main    Use a branch, tag, or commit (default: main)\n")
    cat("  --help        Show this help\n")
    cat("\nGitHub mode writes results in the current directory.\n")
    cat("It is selected automatically when requested local steps are absent.\n")
    cat("For a private repository, set GH_TOKEN or GITHUB_TOKEN first.\n")
    cat("\nInteractive START runs all steps without launcher pauses.\n")
    cat(
      "For syntax checks, listings or partial runs,",
      " use explicit Rscript arguments:\n",
      sep = ""
    )
    cat("  Rscript LauncheR_START.R --check\n")
    cat("  Rscript LauncheR_START.R --github --check\n")
    return(invisible(NULL))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Discover source-frame and command-line launcher paths
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Search call frames and Rscript if START supplies no usable path
  valid_hint <- is.character(launcher_file_hint) &&
    length(launcher_file_hint) == 1L &&
    !is.na(launcher_file_hint) &&
    file.exists(launcher_file_hint) &&
    !dir.exists(launcher_file_hint)
  source_files <- character(0)
  rscript_file <- character(0)
  if (!valid_hint) {
    # 3.2 Inspect source paths from the newest call frame to the oldest
    source_files <- unlist(
      lapply(rev(sys.frames()), function(frame) {
        source_file <- frame$ofile
        if (
          !is.character(source_file) ||
            length(source_file) != 1L ||
            is.na(source_file) ||
            !nzchar(source_file)
        ) {
          return(character(0))
        }
        source_file <- path.expand(source_file)
        if (file.exists(source_file)) {
          return(source_file)
        }
        # 3.3 Retry a missing path from the frame's original working directory
        original_directory <- frame$owd
        if (
          is.character(original_directory) &&
            length(original_directory) == 1L &&
            !is.na(original_directory) &&
            nzchar(original_directory)
        ) {
          source_from_original_directory <- file.path(
            original_directory,
            source_file
          )
          if (file.exists(source_from_original_directory)) {
            return(source_from_original_directory)
          }
        }
        character(0)
      }),
      use.names = FALSE
    )
    # 3.4 Extract the path from the first Rscript --file argument
    launcher_flag <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(launcher_flag)) {
      rscript_file <- sub("^--file=", "", launcher_flag[[1L]])
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Resolve the launcher path and select the project root
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Decode Rscript's ~+~ encoding for spaces in the file path
  rscript_file <- gsub("~+~", " ", rscript_file, fixed = TRUE)
  # 4.2 Resolve the first existing file from START, source frames, or Rscript
  launcher_candidates <- c(
    launcher_file_hint,
    source_files,
    path.expand(rscript_file)
  )
  launcher_candidates <- unique(launcher_candidates[
    file.exists(launcher_candidates) & !dir.exists(launcher_candidates)
  ])
  launcher_file <- if (length(launcher_candidates)) {
    normalizePath(launcher_candidates[[1L]], winslash = "/", mustWork = TRUE)
  } else {
    character(0)
  }
  # 4.3 Read the project root from the R option or JC_EOSC_PROJECT_ROOT
  configured_root <- getOption(
    "job-crafting-eosc.project_root",
    Sys.getenv("JC_EOSC_PROJECT_ROOT", unset = "")
  )
  if (
    !is.character(configured_root) ||
      length(configured_root) != 1L ||
      is.na(configured_root)
  ) {
    stop(
      "Project root must be one non-missing character string.",
      call. = FALSE
    )
  }
  # 4.4 Use the configured root or search the working and launcher directories
  local_root_candidates <- if (nzchar(configured_root)) {
    expanded_root <- path.expand(configured_root)
    if (!dir.exists(expanded_root)) {
      stop(
        "Configured project root is not an existing directory: ",
        expanded_root,
        call. = FALSE
      )
    }
    normalizePath(expanded_root, winslash = "/", mustWork = TRUE)
  } else {
    unique(c(
      normalizePath(getwd(), winslash = "/", mustWork = TRUE),
      if (length(launcher_file)) dirname(launcher_file)
    ))
  }
  if (!length(launcher_file)) {
    message(
      "Launcher file path unavailable; using project directory: ",
      local_root_candidates[[1L]]
    )
  }
  # 4.5 Define workflow filenames and the two-digit step filename pattern
  workflow_files <- sprintf("%02d_Step.R", workflow_ids)
  step_pattern <- "^[0-9]{2}_Step\\.R$"
  # 4.6 Return sorted script paths grouped by existing source directory
  list_step_files <- function(root) {
    directories <- c(root, file.path(root, "steps"), file.path(root, "code"))
    directories <- directories[dir.exists(directories)]
    files <- lapply(directories, function(directory) {
      sort(list.files(directory, pattern = step_pattern, full.names = TRUE))
    })
    names(files) <- directories
    files
  }
  complete_local_set <- FALSE
  local_project_root <- local_root_candidates[[1L]]
  # 4.7 Select the first project root with a qualifying script directory
  for (root in local_root_candidates) {
    for (files in list_step_files(root)) {
      # 4.8 Require the requested range and allow later steps through 15
      local_files <- basename(files)
      if (
        all(required_files %in% local_files) &&
          !length(setdiff(local_files, workflow_files))
      ) {
        complete_local_set <- TRUE
        break
      }
    }
    if (complete_local_set) {
      local_project_root <- root
      break
    }
  }
  # 4.9 Fall back to GitHub if no local directory meets the step requirements
  if (!github_mode && !complete_local_set) {
    github_mode <- TRUE
    github_mode_automatic <- TRUE
    message(
      sprintf(
        "Required local Steps 00-%02d not found; switching to GitHub mode.",
        final_id
      )
    )
  }
  # 4.10 Use the working directory for GitHub unless a project root is set
  project_root <- if (nzchar(configured_root)) {
    local_project_root
  } else if (github_mode) {
    normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  } else {
    local_project_root
  }
  # 4.11 Restore the caller's working directory when the launcher exits
  original_directory <- getwd()
  on.exit(setwd(original_directory), add = TRUE)
  setwd(project_root)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5. Acquire or reuse a GitHub snapshot and verify its integrity
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.1 Set the default source metadata and script directory for local runs
  source_repository <- "local files"
  source_ref <- "not applicable"
  resolved_sha <- "not available"
  source_root <- project_root
  if (github_mode) {
    # 5.2 Prefer GH_TOKEN and use GITHUB_TOKEN as a fallback
    github_token <- Sys.getenv("GH_TOKEN", unset = "")
    if (!nzchar(github_token)) {
      github_token <- Sys.getenv("GITHUB_TOKEN", unset = "")
    }
    # 5.3 Build GitHub request headers with optional bearer authentication
    github_headers <- function(accept) {
      headers <- c(
        Accept = accept,
        `X-GitHub-Api-Version` = "2022-11-28",
        `User-Agent` = "JC-EOSC-Step-Launcher"
      )
      if (nzchar(github_token)) {
        headers <- c(headers, Authorization = paste("Bearer", github_token))
      }
      headers
    }
    # 5.4 Require successful downloads with nonempty output files
    github_download <- function(
      url,
      destination,
      accept,
      resource = "requested resource"
    ) {
      status <- tryCatch(
        suppressWarnings(utils::download.file(
          url = url,
          destfile = destination,
          method = "libcurl",
          mode = "wb",
          quiet = TRUE,
          headers = github_headers(accept)
        )),
        error = function(e) e
      )
      valid_download <- !inherits(status, "error") &&
        isTRUE(as.integer(status) == 0L) &&
        file.exists(destination) &&
        isTRUE(file.info(destination)$size > 0L)
      if (!valid_download) {
        stop(
          paste0(
            "GitHub download failed for ",
            resource,
            ". Check that the file exists and that the repository is ",
            "accessible. Private repositories require a read-only GH_TOKEN ",
            "or GITHUB_TOKEN with Contents access."
          ),
          call. = FALSE
        )
      }
      invisible(destination)
    }
    github_api <- paste0("https://api.github.com/repos/", repository)
    # 5.5 Use a full commit ID directly or resolve the ref through GitHub
    if (grepl("^[0-9a-fA-F]{40}$", repository_ref)) {
      resolved_sha <- tolower(repository_ref)
    } else {
      sha_file <- tempfile("jc_commit_", fileext = ".txt")
      on.exit(unlink(sha_file, force = TRUE), add = TRUE)
      github_download(
        paste0(
          github_api,
          "/commits/",
          utils::URLencode(repository_ref, reserved = TRUE)
        ),
        sha_file,
        "application/vnd.github.sha",
        paste("repository reference", repository_ref)
      )
      resolved_sha <- trimws(paste(
        readLines(sha_file, warn = FALSE, encoding = "UTF-8"),
        collapse = ""
      ))
    }
    # 5.6 Require a 40-character hexadecimal commit ID
    if (!grepl("^[0-9a-f]{40}$", resolved_sha)) {
      stop("GitHub returned an invalid commit identifier.", call. = FALSE)
    }
    # 5.7 Store snapshots under .jc_sources by commit and final step
    source_parent <- file.path(project_root, ".jc_sources")
    if (
      !dir.exists(source_parent) &&
        !dir.create(source_parent, recursive = TRUE, showWarnings = FALSE)
    ) {
      stop("Cannot create the GitHub source-cache directory.", call. = FALSE)
    }
    source_root <- file.path(
      source_parent,
      paste0(resolved_sha, "_through_", sprintf("%02d", final_id))
    )
    # 5.8 Compute SHA-256 with tools or fall back to the digest package
    sha256_files <- function(files) {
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
    # 5.9 Stage a new snapshot in a temporary directory and clean up on failure
    if (!dir.exists(source_root)) {
      staging_root <- tempfile("download_", tmpdir = source_parent)
      if (!dir.create(staging_root, showWarnings = FALSE)) {
        stop(
          "Cannot create the temporary GitHub download directory.",
          call. = FALSE
        )
      }
      staging_complete <- FALSE
      on.exit(
        {
          if (!staging_complete && dir.exists(staging_root)) {
            unlink(staging_root, recursive = TRUE, force = TRUE)
          }
        },
        add = TRUE
      )
      # 5.10 Download each required script at the resolved commit
      for (step_file in required_files) {
        github_download(
          paste0(github_api, "/contents/", step_file, "?ref=", resolved_sha),
          file.path(staging_root, step_file),
          "application/vnd.github.raw+json",
          step_file
        )
      }
      # 5.11 Parse staged scripts to check R syntax
      staged_files <- file.path(staging_root, required_files)
      invisible(lapply(staged_files, parse, keep.source = FALSE))
      # 5.12 Record provenance and both MD5 and SHA-256 digests for each script
      source_manifest <- data.frame(
        repository = repository,
        requested_ref = repository_ref,
        commit_sha = resolved_sha,
        script = required_files,
        md5 = unname(tools::md5sum(staged_files)),
        sha256 = sha256_files(staged_files),
        stringsAsFactors = FALSE
      )
      if (anyNA(source_manifest$sha256) || anyNA(source_manifest$md5)) {
        stop("Cannot hash the staged GitHub scripts.", call. = FALSE)
      }
      # 5.13 Publish the staged snapshot after writing its digest manifest
      utils::write.csv(
        source_manifest,
        file.path(staging_root, "source_manifest.csv"),
        row.names = FALSE,
        na = ""
      )
      if (!file.rename(staging_root, source_root)) {
        stop(
          "Cannot finalize the verified GitHub source snapshot.",
          call. = FALSE
        )
      }
      staging_complete <- TRUE
    }
    # 5.14 Require exactly the requested numbered scripts, each a nonempty file
    cached_files <- file.path(source_root, required_files)
    cached_steps <- list.files(source_root, pattern = step_pattern)
    sizes <- file.size(cached_files)
    if (any(dir.exists(cached_files)) || anyNA(sizes) || any(sizes <= 0)) {
      stop("The cached GitHub source snapshot is incomplete.", call. = FALSE)
    }
    if (!setequal(cached_steps, required_files)) {
      stop("Unexpected scripts in the cached GitHub snapshot.", call. = FALSE)
    }
    manifest_path <- file.path(source_root, "source_manifest.csv")
    if (!file.exists(manifest_path) || dir.exists(manifest_path)) {
      stop("The cached GitHub source manifest is missing.", call. = FALSE)
    }
    # 5.15 Read the manifest as text to preserve identifiers and digest values
    manifest <- tryCatch(
      utils::read.csv(
        manifest_path,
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
    # 5.16 Require one manifest row per script and SHA-256, MD5, or both
    fields <- c("repository", "requested_ref", "commit_sha", "script")
    algorithms <- intersect(c("sha256", "md5"), names(manifest))
    if (
      !length(algorithms) ||
        anyDuplicated(names(manifest)) ||
        !setequal(names(manifest), c(fields, algorithms)) ||
        nrow(manifest) != length(required_files) ||
        !setequal(manifest$script, required_files)
    ) {
      stop("Invalid cache manifest columns or script set.", call. = FALSE)
    }
    # 5.17 Match the repository and resolved commit regardless of the ref name
    if (
      !isTRUE(all(tolower(manifest$repository) == tolower(repository))) ||
        !isTRUE(all(tolower(manifest$commit_sha) == resolved_sha))
    ) {
      stop("Cache manifest repository or commit mismatch.", call. = FALSE)
    }
    # 5.18 Match manifest rows by filename and verify every recorded digest
    manifest <- manifest[match(required_files, manifest$script), , drop = FALSE]
    for (algorithm in algorithms) {
      actual <- if (algorithm == "sha256") {
        sha256_files(cached_files)
      } else {
        unname(tools::md5sum(cached_files))
      }
      recorded <- tolower(manifest[[algorithm]])
      mismatch <- is.na(actual) | is.na(recorded) | actual != recorded
      if (any(mismatch)) {
        stop(
          "Cache manifest ",
          algorithm,
          " mismatch for ",
          paste(required_files[mismatch], collapse = ", "),
          call. = FALSE
        )
      }
    }
    # 5.19 Parse cached scripts after integrity verification
    invisible(lapply(cached_files, parse, keep.source = FALSE))
    # 5.20 Record the source and report automatic GitHub selection
    source_repository <- paste0("https://github.com/", repository)
    source_ref <- repository_ref
    if (github_mode_automatic) {
      message("GitHub source selected automatically: ", source_repository)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6. Discover step scripts and validate the requested sequence
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 6.1 Discover numbered scripts in the source root, steps/, and code/
  files_by_directory <- list_step_files(source_root)
  candidate_directories <- names(files_by_directory)
  # 6.2 Require exactly one directory containing numbered step scripts
  active_directories <- which(lengths(files_by_directory) > 0L)
  if (!length(active_directories)) {
    stop(
      "No NN_Step.R scripts found in the root, steps/, or code/.",
      call. = FALSE
    )
  }
  if (length(active_directories) > 1L) {
    locations <- paste(
      candidate_directories[active_directories],
      collapse = "\n  "
    )
    stop(
      base::paste0(
        "Step scripts were found in multiple directories.",
        " Keep one canonical set:\n  "
      ),
      locations,
      call. = FALSE
    )
  }
  # 6.3 Derive step identifiers from filenames in the selected directory
  step_directory <- candidate_directories[active_directories]
  step_files <- files_by_directory[[active_directories]]
  detected_files <- basename(step_files)
  ids <- as.integer(sub("_Step\\.R$", "", detected_files))
  # 6.4 Compare filenames with the requested range and the full workflow
  missing_files <- setdiff(required_files, detected_files)
  unexpected_files <- setdiff(detected_files, workflow_files)
  print_source_summary <- function() {
    cat("Source: ", source_repository, "\n", sep = "")
    cat("Requested ref: ", source_ref, "\n", sep = "")
    cat("Resolved commit: ", resolved_sha, "\n", sep = "")
  }
  # 6.5 List all detected scripts and report missing or unexpected filenames
  if (show_list) {
    print_source_summary()
    cat(sprintf("Detected steps in %s:\n", step_directory))
    for (i in seq_along(step_files)) {
      cat(sprintf("  %02d  %s\n", ids[i], detected_files[i]))
    }
    if (length(missing_files)) {
      cat(
        "Missing required steps: ",
        paste(missing_files, collapse = ", "),
        "\n",
        sep = ""
      )
    }
    if (length(unexpected_files)) {
      cat(
        "Unexpected numbered steps: ",
        paste(unexpected_files, collapse = ", "),
        "\n",
        sep = ""
      )
    }
    return(invisible(NULL))
  }
  # 6.6 Require distinct step IDs and the complete requested sequence in order
  if (
    anyDuplicated(ids) ||
      length(missing_files) ||
      length(unexpected_files) ||
      !identical(ids[ids %in% required_ids], required_ids)
  ) {
    details <- c(
      if (length(missing_files)) {
        paste("Missing:", paste(missing_files, collapse = ", "))
      },
      if (length(unexpected_files)) {
        paste("Unexpected:", paste(unexpected_files, collapse = ", "))
      }
    )
    stop(
      sprintf(
        paste0(
          "The launcher requires a continuous sequence from 00_Step.R",
          " through %02d_Step.R. %s"
        ),
        final_id,
        paste(details, collapse = " | ")
      ),
      call. = FALSE
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7. Select all steps through the requested limit
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.1 Exclude later steps from syntax checks and execution
  selected_indices <- which(ids <= final_id)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 8. Validate the syntax of selected step scripts
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 8.1 Parse all selected scripts and print each success only in --check mode
  for (i in selected_indices) {
    parse(file = step_files[[i]], keep.source = FALSE)
    if (check_only) {
      cat(sprintf("  OK  %s\n", detected_files[i]))
    }
  }
  # 8.2 Report source details and exit check mode before creating run logs
  if (check_only) {
    print_source_summary()
    cat("Syntax validation completed. No analysis was run.\n")
    return(invisible(NULL))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 9. Initialize run logs and record source provenance
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 9.1 Name the run directory with a UTC timestamp and the process ID
  run_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S", tz = "UTC")
  run_directory <- file.path(
    project_root,
    "logs",
    paste0("run_", run_stamp, "_", Sys.getpid())
  )
  if (!dir.create(run_directory, recursive = TRUE, showWarnings = FALSE)) {
    stop("Cannot create the run log directory.", call. = FALSE)
  }
  # 9.2 Use the resolved GitHub commit or the local Git HEAD when available
  git_sha <- if (github_mode) {
    resolved_sha
  } else {
    local_sha <- tryCatch(
      suppressWarnings(system2(
        "git",
        c("-C", shQuote(step_directory), "rev-parse", "--short=12", "HEAD"),
        stdout = TRUE,
        stderr = FALSE
      )),
      error = function(e) character(0)
    )
    if (
      length(local_sha) != 1L ||
        !is.null(attr(local_sha, "status"))
    ) {
      "not available"
    } else {
      local_sha
    }
  }
  utc_now <- function() {
    format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  }
  # 9.3 Record source provenance, R version, directories, and selected range
  metadata <- c(
    paste("Start:", utc_now()),
    paste("Git commit:", git_sha),
    paste("R version:", R.version.string),
    paste("Project root:", project_root),
    paste("Source repository:", source_repository),
    paste("Requested ref:", source_ref),
    paste("Resolved commit:", resolved_sha),
    paste("Step directory:", step_directory),
    paste("Selected steps: 00 through", sprintf("%02d", final_id))
  )
  writeLines(metadata, file.path(run_directory, "run_metadata.txt"))
  # 9.4 Mark selected steps as PENDING and other detected steps as NOT_SELECTED
  report <- data.frame(
    step = ids,
    script = detected_files,
    status = ifelse(ids %in% ids[selected_indices], "PENDING", "NOT_SELECTED"),
    duration_sec = rep(NA_real_, length(ids)),
    started_utc = rep("", length(ids)),
    finished_utc = rep("", length(ids)),
    stringsAsFactors = FALSE
  )
  # 9.5 Define the run log writers and save the initial step status table
  report_file <- file.path(run_directory, "step_status.csv")
  save_report <- function() {
    utils::write.csv(report, file = report_file, row.names = FALSE, na = "")
  }
  save_session_info <- function() {
    writeLines(
      capture.output(sessionInfo()),
      file.path(run_directory, "sessionInfo.txt")
    )
  }
  save_report()

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10. Execute selected steps sequentially and record their status
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 10.1 Omit ANSI colors when NO_COLOR is nonempty or TERM is empty or dumb
  colored <- function(x, code) {
    terminal <- Sys.getenv("TERM", unset = "")
    if (
      nzchar(Sys.getenv("NO_COLOR")) ||
        terminal %in% c("", "dumb")
    ) {
      return(x)
    }
    paste0("\033[", code, "m", x, "\033[0m")
  }
  progress_bar <- function(n, total, width = 24L) {
    filled <- as.integer(round(width * n / total))
    paste0("[", strrep("#", filled), strrep("-", width - filled), "]")
  }
  cat("\n")
  cat(colored("===============================================\n", "36"))
  cat(colored("   JC-EOSC | R ANALYSIS LAUNCHER\n", "1;36"))
  cat(colored("===============================================\n", "36"))
  cat("Repository commit: ", git_sha, "\n", sep = "")
  cat("Source:            ", source_repository, "\n", sep = "")
  cat("Virtual machine:    ", Sys.info()[["nodename"]], "\n", sep = "")
  cat("R version:          ", as.character(getRversion()), "\n", sep = "")
  cat(
    "Steps selected:     ",
    length(selected_indices),
    " / ",
    length(ids),
    "\n",
    sep = ""
  )
  cat("Run record:         ", run_directory, "\n\n", sep = "")
  # 10.2 Share one environment across steps with globalenv() as its parent
  shared_workspace <- new.env(parent = globalenv())
  total_start <- Sys.time()
  # 10.3 Use R console input for interactive pauses and process stdin in batch
  pause_input <- stdin()
  if (pause && !interactive() && length(selected_indices) > 1L) {
    pause_input <- file("stdin", open = "r")
    on.exit(close(pause_input), add = TRUE)
  }
  # 10.4 Execute selected steps in numerical order
  for (position in seq_along(selected_indices)) {
    i <- selected_indices[[position]]
    current_script <- step_files[[i]]
    # 10.5 Reset the working directory to the project root before each step
    setwd(project_root)
    cat(colored(
      sprintf(
        "\n>> STEP %02d (%d/%d): %s\n",
        ids[i],
        position,
        length(selected_indices),
        detected_files[i]
      ),
      "1;34"
    ))
    # 10.6 Save the start time and RUNNING status before sourcing the script
    started <- Sys.time()
    report$status[i] <- "RUNNING"
    report$started_utc[i] <- utc_now()
    save_report()
    # 10.7 Source the script in the shared environment and capture R errors
    failure <- tryCatch(
      {
        source(
          file = current_script,
          local = shared_workspace,
          echo = FALSE,
          chdir = FALSE
        )
        NULL
      },
      error = function(e) e
    )
    # 10.8 Record elapsed seconds and the UTC finish time
    report$duration_sec[i] <- round(
      as.numeric(difftime(
        Sys.time(),
        started,
        units = "secs"
      )),
      2L
    )
    report$finished_utc[i] <- utc_now()
    # 10.9 Save the failure record and session details, then stop execution
    if (inherits(failure, "error")) {
      report$status[i] <- "FAILED"
      save_report()
      writeLines(
        conditionMessage(failure),
        file.path(run_directory, sprintf("Step_%02d_Error.txt", ids[i]))
      )
      save_session_info()
      cat(
        colored(
          sprintf("FAILED STEP %02d: %s\n", ids[i], conditionMessage(failure)),
          "1;31"
        ),
        file = stderr()
      )
      cat("Report: ", report_file, "\n", sep = "")
      stop(
        sprintf("Step %02d failed; see the run report above.", ids[i]),
        call. = FALSE
      )
    }
    # 10.10 Save the COMPLETED status and display step progress
    report$status[i] <- "COMPLETED"
    save_report()
    cat(colored(
      sprintf(
        "OK %s %d/%d | %.2f s\n",
        progress_bar(position, length(selected_indices)),
        position,
        length(selected_indices),
        report$duration_sec[i]
      ),
      "1;32"
    ))
    # 10.11 Stop on EOF at a pause and leave remaining selected steps PENDING
    if (pause && position < length(selected_indices)) {
      cat("Press ENTER to continue (q + ENTER to stop): ")
      answer <- readLines(con = pause_input, n = 1L, warn = FALSE)
      if (!length(answer)) {
        stop("No stdin available for --pause.", call. = FALSE)
      }
      # 10.12 On q or quit, mark remaining steps as NOT_RUN and return
      if (tolower(trimws(answer[[1L]])) %in% c("q", "quit")) {
        remaining <- selected_indices[(position + 1L):length(selected_indices)]
        report$status[remaining] <- "NOT_RUN"
        save_report()
        cat("Pipeline interrupted at user request.\n")
        save_session_info()
        return(invisible(report))
      }
    }
  }
  # 10.13 Save session details and report elapsed time after the last step
  save_session_info()
  total_seconds <- as.numeric(difftime(
    Sys.time(),
    total_start,
    units = "secs"
  ))
  cat(colored("\nPIPELINE COMPLETED SUCCESSFULLY\n", "1;32"))
  cat(sprintf("Elapsed: %.2f seconds\n", total_seconds))
  cat("Step status: ", report_file, "\n", sep = "")
  cat("Git commit:  ", git_sha, "\n", sep = "")
  invisible(report)
}
