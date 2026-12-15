################################################################################
################.██╗....██╗██████╗.██╗████████╗███████╗██████╗..################
################.██║....██║██╔══██╗██║╚══██╔══╝██╔════╝██╔══██╗.################
################.██║.█╗.██║██████╔╝██║...██║...█████╗..██████╔╝.################
################.██║███╗██║██╔══██╗██║...██║...██╔══╝..██╔══██╗.################
################.╚███╔███╔╝██║..██║██║...██║...███████╗██║..██║.################
################..╚══╝╚══╝.╚═╝..╚═╝╚═╝...╚═╝...╚══════╝╚═╝..╚═╝.################
################################################################################
####         Reproducible manuscript and supplementary material for         ####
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
# START means executing the whole saved file, including the driver definition. #
# In Positron, use Source R File. In RStudio, use Source.                      #
# R console: source("WriteR.R")                                                #
# Terminal: Rscript WriteR.R (use doctor to verify inputs before rendering).   #
# Offline check: Rscript WriteR.R check verifies the four saved documents.     #
# For an R-session check, set this option before sourcing the file.            #
# options("job-crafting-eosc.writer.args" = "doctor")                          #
jc_eosc_writer_main <- local({                                                 #
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1. Configure the writer
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  formats <- c("docx", "pdf")
  parse_config <- function(args) {
    # 1.1 Select both publication formats unless one format is requested
    if (!is.character(args) || anyNA(args)) {
      stop("Writer arguments must be nonmissing strings.", call. = FALSE)
    }
    modes <- c("all", formats, "doctor", "check", "help", "pin")
    keys <- sub("=.*$", "", args)
    valued <- keys %in% c("--eosc", "--commit") & grepl("=.+$", args)
    mode <- sub("^--", "", args[!valued])
    if (!length(mode)) mode <- "all"
    if (length(mode) != 1L || !mode %in% modes || anyDuplicated(keys[valued])) {
      stop("Invalid arguments. Use --help for usage.", call. = FALSE)
    }

    # 1.2 Keep maintenance actions separate from the public build
    value <- function(key) {
      at <- match(key, keys)
      if (is.na(at)) "" else substring(args[[at]], nchar(key) + 2L)
    }
    eosc <- value("--eosc")
    pin <- value("--commit")
    if (mode == "pin") {
      if (!nzchar(eosc) || !grepl("^[0-9a-f]{40}$", pin)) {
        stop("The pin action needs --eosc=DIR and --commit=FULL_SHA.")
      }
    } else if (nzchar(pin) || (nzchar(eosc) && mode %in% c("help", "check"))) {
      stop("These options do not apply to the requested action.")
    }
    selected <- if (mode %in% formats) mode else formats
    list(mode = mode, formats = selected, eosc = eosc, pin = pin)
  }

  # 1.3 Explain the two checks without opening the project or contacting GitHub
  show_help <- function() {
    cat(
      "AxelF v5 | Manuscript and supplementary material\n",
      "  Rscript WriteR.R [all|docx|pdf|doctor|check]\n\n",
      "  all       Generate and verify Word and PDF together (default)\n",
      "  docx      Create both editable Frontiers documents\n",
      "  pdf       Typeset both preprints with LuaLaTeX\n",
      "  doctor    Verify software, GitHub inputs, tables and plots\n",
      "  check     Verify all four saved documents offline\n",
      "  --help    Show these commands\n\n",
      "The public build uses inventory/results-lock.json.\n",
      "Maintainers can use --eosc=DIR to preview a staged VM export.\n",
      "Use pin --commit=FULL_SHA --eosc=DIR only for an unpinned project.\n",
      sep = ""
    )
    invisible(NULL)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Locate the saved project and isolate its R session
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Resolve the source frame before consulting the Rscript command line
  locate_writer <- function() {
    for (frame in rev(sys.frames())) {
      path <- frame$ofile
      if (!is.character(path) || length(path) != 1L || is.na(path)) next
      if (!nzchar(path)) next
      path <- path.expand(path)
      absolute <- startsWith(path, "/") ||
        startsWith(path, "\\\\") ||
        grepl("^[A-Za-z]:[/\\\\]", path)
      if (!absolute && length(frame$owd) == 1L) {
        path <- file.path(frame$owd, path)
      }
      if (file.exists(path) && !dir.exists(path)) {
        return(list(path = normalizePath(path), batch = FALSE))
      }
    }
    arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(arg)) {
      path <- sub("^--file=", "", arg[[1L]])
      path <- gsub("~+~", " ", path, fixed = TRUE)
      if (file.exists(path) && !dir.exists(path)) {
        return(list(path = normalizePath(path), batch = TRUE))
      }
    }
    list(path = "", batch = FALSE)
  }
  writer <- locate_writer()

  # 2.2 Check the project root even when Positron starts in another folder
  project_root <- function() {
    root <- if (nzchar(writer$path)) dirname(writer$path) else getwd()
    needed <- c(
      "WriteR.R", "supplementary.qmd", "_quarto.yml", "results-source.yml",
      "R/build.R", "inventory/github.sha256", "editorial/frontiers",
      "manuscript.qmd", "inventory/paper-figures.sha256", "editorial/paper"
    )
    if (!all(file.exists(file.path(root, needed)))) {
      stop("Open the full Quarto project containing WriteR.R.")
    }
    root
  }

  # 2.3 Load project helpers inside the driver and leave user objects intact
  load_modules <- function() {
    modules <- c(
      "build", "frontiers", "frontiers-check", "preprint-check",
      paste0("paper-t", 1:4), "paper-word", "paper-check"
    )
    target <- environment(load_modules)
    for (module in modules) {
      path <- file.path("R", paste0(module, ".R"))
      source(path, local = target, encoding = "UTF-8")
    }
    front_source()
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Check dependencies and record the reporting environment
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Report missing R packages without changing the user's library
  check_packages <- function() {
    packages <- c(
      "digest", "jsonlite", "knitr", "processx", "rmarkdown",
      "xml2", "yaml", "zip", "pdftools"
    )
    available <- vapply(packages, requireNamespace, logical(1), quietly = TRUE)
    if (!all(available)) {
      missing <- paste(sprintf('"%s"', packages[!available]), collapse = ", ")
      stop("In the R console, run install.packages(c(", missing, ")).")
    }
    packages
  }

  # 3.2 Require the TeX toolchain only for a PDF build or full preflight
  runtime_info <- function(config, packages) {
    if (!nzchar(Sys.which("quarto")) || !nzchar(Sys.which("git"))) {
      stop("Put Quarto and Git on PATH in the current terminal.")
    }
    pdf <- config$mode %in% c("pdf", "all", "doctor")
    info <- writer_environment(packages, pdf)
    info$git <- system2("git", "--version", stdout = TRUE)[1L]
    info$poppler <- as.character(pdftools::poppler_config()$version)
    info
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Verify the inputs and prepare the two documents
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  prepare_document <- function(cfg, plan, work) {
    # 4.1 Verify the selected commit and file digests before reading estimates
    # The lock selects one GitHub revision for all 135 public inputs.
    # An explicit VM preview checks one of the two export receipts.
    message("AxelF WriteR v5 | ", plan$mode, " build")
    inputs <- acquire_results(cfg, plan, work)

    # 4.2 Build the editable manuscript and verify its four tables
    # Quarto reads this verified Word file even when only PDF is requested.
    dir.create(file.path(work, "paper"), mode = "0700")
    manuscript <- file.path(work, "paper", "manuscript.docx")
    paper_word(inputs$root, manuscript)
    message("Verified 334 cells in four manuscript tables.")
    message("Table 4 | CSV 23 verified. 10 means, 10 SEs, 10 pointwise CIs.")

    # 4.3 Rebuild the 25 supplementary tables and check the approved text
    # Keep APP and CP distinct. Restore BCH contrasts to the original units
    # and check Holm adjustments within each family before display rounding.
    sums <- read_sums(file.path(work, "inputs.sha256"))
    doc <- front_build(inputs$root, sums)
    message("Verified 3,555 cells in 25 tables and all approved wording.")

    # 4.4 Render each supplementary plot once for both formats
    # Hash the PNGs from this run because font rendering varies by system.
    images <- public_figures(inputs$root, file.path(work, "figures"))
    write_sums(images, file.path(work, "png.sha256"))
    list(doc = doc, inputs = inputs, images = images, paper = manuscript)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5. Render and validate the selected documents
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  output <- function(ext) file.path("_output", writer_files(ext))

  # 5.1 Keep Quarto caches, intermediate files and plots in the run directory
  stage_project <- function(work) {
    path <- file.path(work, "quarto")
    sources <- c(
      "R", "editorial", "inventory", "results-source.yml", "references.bib",
      "_quarto.yml", "manuscript.qmd", "supplementary.qmd"
    )
    if (!dir.create(path, mode = "0700") ||
        !all(file.copy(sources, path, recursive = TRUE))) {
      stop("Cannot stage the temporary Quarto project.")
    }
    path
  }

  # 5.2 Run one Quarto source with its explicit format and check the exit code
  quarto_render <- function(name, ext) {
    args <- c("render", paste0(name, ".qmd"), "--to", ext)
    status <- system2(Sys.which("quarto"), args)
    if (status != 0L) stop("Quarto failed to render ", name, ".", ext)
  }

  # 5.3 Save the verified Word manuscript and typeset the requested PDF
  render_paper <- function(selected, data) {
    message("1/2 | Manuscript")
    dir.create("_output", showWarnings = FALSE)
    if ("docx" %in% selected) {
      path <- "_output/manuscript.docx"
      if (!file.copy(data$paper, path)) stop("Cannot stage the manuscript.")
      paper_verify_word(path)
      message("PASS ", path, " SHA-256 ", writer_hash(path))
    }
    if ("pdf" %in% selected) {
      path <- "_output/manuscript.pdf"
      quarto_render("manuscript", "pdf")
      paper_verify_pdf(path)
      message("PASS ", path, " SHA-256 ", writer_hash(path))
    }
  }

  # 5.4 Typeset the supplement only after the paper has passed its checks
  render_documents <- function(project, selected, data) {
    previous <- setwd(project)
    on.exit(setwd(previous))
    render_paper(selected, data)
    message("2/2 | Supplementary material")
    for (ext in selected) {
      quarto_render("supplementary", ext)
      path <- file.path("_output", paste0("supplementary.", ext))
      if (ext == "docx") front_verify_word(path)
      if (ext == "pdf") preprint_check(path, data$doc)
      message("PASS ", path, " SHA-256 ", writer_hash(path))
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6. Save the verified documents and their provenance
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  save_build <- function(project, selected, runtime, cfg, plan, data, start) {
    # 6.1 Preserve existing outputs until all files and records are valid
    for (path in c("_output", "_verification")) {
      if (!dir.exists(path) && !dir.create(path)) stop("Cannot create ", path)
    }
    backup <- tempfile("previous-", tmpdir = "_verification")
    if (!dir.create(backup)) stop("Cannot stage previous output.")
    complete <- FALSE
    staged <- character()
    on.exit({
      for (path in staged) {
        saved <- file.path(backup, basename(path))
        if (!complete) {
          if (file.exists(path)) unlink(path)
          if (file.exists(saved) && !file.rename(saved, path)) {
            warning("Previous output retained in ", saved)
          }
        } else if (file.exists(saved)) {
          unlink(saved)
        }
      }
      if (!length(list.files(backup, all.files = TRUE, no.. = TRUE))) {
        unlink(backup, recursive = TRUE)
      }
    })
    records <- file.path("_verification", c("build.json", "SHA256SUMS.txt"))
    for (path in c(output(selected), records)) {
      saved <- file.path(backup, basename(path))
      if (file.exists(path) && !file.rename(path, saved)) {
        stop("Close the previous file and try again: ", path)
      }
      staged <- c(staged, path)
    }

    # 6.2 Check each destination against the verified temporary file
    for (path in output(selected)) {
      verified <- file.path(project, path)
      if (!file.copy(verified, path, overwrite = FALSE) ||
          !identical(writer_hash(verified), writer_hash(path))) {
        stop("Could not save verified output: ", path)
      }
    }

    # 6.3 Bind the run record to the Git commit and the delivered file hashes
    writer_record(
      runtime, selected, cfg, plan, data$inputs, data$images, start
    )
    writer_check_record()
    complete <- TRUE
    message("PASS: verified the ", plan$mode, " build. No models re-estimated.")
    invisible(TRUE)
  }

  # 6.4 Verify the complete release offline against its build record
  check_release <- function() {
    info <- writer_check_record(require_both = TRUE)
    paper_verify_word("_output/manuscript.docx")
    paper_verify_pdf("_output/manuscript.pdf")
    front_verify_word("_output/supplementary.docx")
    if (pdftools::pdf_info("_output/supplementary.pdf")$pages != 45L) {
      stop("Unexpected PDF length.")
    }
    message(
      "PASS: verified all four files from the ", info$source_mode,
      " build. Exact file hashes match. No download performed."
    )
    invisible(TRUE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7. Coordinate the writer
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  function(args = NULL) {
    # 7.1 Prefer explicit arguments, then batch arguments or the R option
    if (is.null(args)) {
      args <- if (writer$batch && !interactive()) {
        commandArgs(trailingOnly = TRUE)
      } else {
        getOption("job-crafting-eosc.writer.args", character(0))
      }
    }
    config <- parse_config(args)
    if (config$mode == "help") return(show_help())

    # 7.2 Restore the caller's directory and settings on every exit path
    previous <- setwd(project_root())
    settings <- options(OutDec = ".")
    prior <- Sys.getenv("AXELF_BUILD_TMP", unset = NA_character_)
    work <- NULL
    on.exit({
      setwd(previous)
      options(settings)
      if (is.na(prior)) {
        Sys.unsetenv("AXELF_BUILD_TMP")
      } else {
        Sys.setenv(AXELF_BUILD_TMP = prior)
      }
      if (!is.null(work)) unlink(work, recursive = TRUE)
    })
    Sys.unsetenv("AXELF_BUILD_TMP")
    packages <- check_packages()
    load_modules()
    cfg <- results_config()
    if (config$mode == "check") return(check_release())

    # 7.3 Use one verified result set throughout this invocation
    runtime <- runtime_info(config, packages)
    plan <- source_plan(cfg, config$eosc, config$pin)
    work <- tempfile("axelf-")
    if (!dir.create(work, mode = "0700")) stop("Cannot reserve a workspace.")
    work <- normalizePath(work, winslash = "/", mustWork = TRUE)
    Sys.setenv(AXELF_BUILD_TMP = work)
    start <- Sys.time()
    data <- prepare_document(cfg, plan, work)

    # 7.4 End preflight and pin actions before starting any Quarto render
    if (config$mode == "doctor") {
      message("PASS: verified inputs and content for ", plan$commit, ".")
      return(invisible(TRUE))
    }
    if (config$mode == "pin") return(record_pin(cfg, plan))

    # 7.5 Validate both documents before saving any output
    project <- stage_project(work)
    render_documents(project, config$formats, data)
    save_build(project, config$formats, runtime, cfg, plan, data, start)
  }
})

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 8. START | Run the writer
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 8.1 Run the saved file after the driver and its helpers are defined
jc_eosc_writer_main()
