#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                  ┳┓┓┏┳┓ ┳┓                                   #
#                                  ┣┫┃┃┃┃ ┃┃                                   #
#                                  ┻┛┗┛┻┗┛┻┛                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#        Runtime versions and checksums for the two publication formats        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Define file checksums and verify the rendering environment
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Compute SHA-256 from the exact bytes stored on disk
writer_hash <- function(path)
  digest::digest(file = path, algo = "sha256", serialize = FALSE)

# 1.2 Read the first version line from each command and reject failed calls
writer_environment <- function(need, pdf = TRUE) {
  lines <- function(cmd, args) {
    value <- system2(cmd, args, stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(value, "status")) || !length(value))
      stop("Unable to run ", cmd)
    trimws(value[1L])
  }
  engine <- NULL

  # 1.3 Check the TeX engine, packages and Latin Modern fonts for PDF output
  if (pdf) {
    if (!nzchar(Sys.which("lualatex")) || !nzchar(Sys.which("kpsewhich"))) {
      stop(paste0(
        "Put LuaLaTeX and kpsewhich (TeX Live or TinyTeX) on PATH. ",
        "See README.md."
      ))
    }
    tex <- c(
      "article.cls", "geometry.sty", "fontspec.sty", "unicode-math.sty",
      "graphicx.sty", "booktabs.sty", "array.sty", "xcolor.sty",
      "hyperref.sty", "bookmark.sty", "lmroman10-regular.otf",
      "latinmodern-math.otf"
    )
    absent <- tex[!vapply(tex, function(file) {
      isTRUE(system2("kpsewhich", file, stdout = FALSE, stderr = FALSE) == 0L)
    }, logical(1))]
    if (length(absent))
      stop("Missing TeX files: ", paste(absent, collapse = ", "))
    engine <- lines("lualatex", "--version")
  }

  # 1.4 Record the operating system and the versions used for rendering
  os <- unname(Sys.info()[["sysname"]])
  if (identical(os, "Linux") && file.exists("/etc/os-release")) {
    distro <- grep(
      "^PRETTY_NAME=", readLines("/etc/os-release", warn = FALSE), value = TRUE
    )
    if (length(distro)) os <- gsub('^PRETTY_NAME="?|"$', "", distro[1L])
  }
  result <- list(
    os = os,
    architecture = R.version$arch,
    R = as.character(getRversion()),
    quarto = lines("quarto", "--version"),
    pandoc = lines("quarto", c("pandoc", "--version")),
    lualatex = engine,
    packages = as.list(setNames(vapply(need, function(p) {
      as.character(utils::packageVersion(p))
    }, ""), need))
  )
  message(
    "Runtime: ", result$os, " ", result$architecture, ", R ", result$R,
    ", Quarto ", result$quarto, ", ", result$pandoc,
    if (pdf) paste0(", ", engine) else ""
  )
  result
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Record the sources and files used in this build
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Hash each requested output and identify it by filename
writer_files <- function(formats) {
  c(paste0("manuscript.", formats), paste0("supplementary.", formats))
}

writer_record <- function(runtime, formats, cfg, plan, inputs, png, start) {
  paths <- file.path("_output", writer_files(formats))
  checksums <- setNames(
    vapply(paths, writer_hash, "", USE.NAMES = FALSE), basename(paths)
  )
  utc <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # 2.2 Link the analysis run, Git commit and image digests to the outputs
  receipt <- list(
    status = "PASS",
    start_utc = utc(start),
    finish_utc = utc(Sys.time()),
    runtime = runtime,
    source_mode = plan$mode,
    github_repository = cfg$repository,
    github_commit = plan$commit,
    github_files_checked = inputs$github_count,
    analysis_run = cfg$analysis_run,
    analysis_code_commit = cfg$analysis_commit,
    statistical_models_rerun = FALSE,
    verified_inputs = length(inputs$sums),
    approved_sha256 = writer_hash("editorial/frontiers/approved.json"),
    manuscript_sha256 = writer_hash("editorial/paper/approved.json"),
    manuscript_figure_sources = as.list(paper_figures()),
    manuscript_table_cells = 334L,
    manuscript_numeric_cells_from_results = 227L,
    manuscript_table4_cells_from_csv23 = 30L,
    manuscript_table4_uncertainty_cells_from_results = 20L,
    local_preview_files = as.list(plan$local),
    manuscript_table4_uncertainty_cells_from_word = 0L,
    base_manifest_sha256 = cfg$manifest_sha256,
    step12_sha256 = as.list(plan$extra),
    png_sha256 = as.list(png),
    output_sha256 = as.list(checksums)
  )

  # 2.3 Save the build record and a directly verifiable checksum list
  jsonlite::write_json(
    receipt, "_verification/build.json", auto_unbox = TRUE, pretty = TRUE,
    null = "null"
  )
  write_sums(checksums, "_verification/SHA256SUMS.txt")
  message(
    "Saved runtime, source, image and output hashes under _verification/."
  )
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Verify the saved outputs offline
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Match the approved content and analysis run to the current project
writer_check_record <- function(require_both = FALSE) {
  file <- "_verification/build.json"
  if (!file.exists(file))
    stop("No build record. Generate the documents first.")
  info <- jsonlite::read_json(file)
  cfg <- results_config()
  if (!identical(info$status, "PASS") ||
      !identical(
        info$approved_sha256, writer_hash("editorial/frontiers/approved.json")
      ) ||
      !identical(info$base_manifest_sha256, cfg$manifest_sha256) ||
      !identical(info$manuscript_sha256,
                 writer_hash("editorial/paper/approved.json")) ||
      !identical(unlist(info$manuscript_figure_sources), paper_figures()) ||
      !identical(info$verified_inputs, 135L) ||
      !identical(info$manuscript_table_cells, 334L) ||
      !identical(info$manuscript_numeric_cells_from_results, 227L) ||
      !identical(info$manuscript_table4_cells_from_csv23, 30L) ||
      !identical(info$manuscript_table4_uncertainty_cells_from_results, 20L) ||
      !identical(info$manuscript_table4_uncertainty_cells_from_word, 0L) ||
      !identical(info$github_repository, cfg$repository) ||
      !identical(info$analysis_run, cfg$analysis_run) ||
      !identical(info$analysis_code_commit, cfg$analysis_commit) ||
      !identical(info$statistical_models_rerun, FALSE) ||
      !info$source_mode %in% c("preview", "public")) {
    stop("Build metadata differs from the current input version.")
  }

  # 3.2 Confirm the Step 12 checksums and the number of files from GitHub
  extra <- unlist(info$step12_sha256)
  check_extra(extra, cfg)
  pin <- source_plan(cfg)
  if (!identical(pin$commit, info$github_commit) ||
      !identical(extra, pin$extra))
    stop("The pinned GitHub inputs have changed.")
  local <- unlist(info$local_preview_files, use.names = FALSE)
  if (info$source_mode == "public") {
    if (length(local) || !identical(info$github_files_checked, 135L))
      stop("A public release requires all 135 inputs from GitHub.")
  } else if (!(identical(local, cfg$step12[1:3]) ||
               identical(local, cfg$step12[4L])) ||
             !identical(info$github_files_checked, 135L - length(local))) {
    stop("Inconsistent preview metadata.")
  }

  # 3.3 Require both Word and PDF files for each document
  files <- names(info$output_sha256)
  allowed <- writer_files(c("docx", "pdf"))
  if (!length(files) || anyDuplicated(files) || !all(files %in% allowed)) {
    stop("Invalid build file list.")
  }
  if (require_both && !setequal(files, allowed)) {
    stop(paste0(
      "The last run produced only one format. ",
      "Run WriteR.R all to validate all four files."
    ))
  }

  # 3.4 Compare each file with its digest in both verification records
  sums <- vapply(files, function(x) writer_hash(file.path("_output", x)), "")
  if (!identical(as.list(sums), info$output_sha256) ||
      !identical(sums, read_sums("_verification/SHA256SUMS.txt"))) {
    stop("Outputs differ from the most recent WriteR build.")
  }
  invisible(info)
}
