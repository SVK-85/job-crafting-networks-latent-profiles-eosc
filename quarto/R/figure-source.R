#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┳┏┓┓┏┳┓┏┓┏┓                                 #
#                                ┣ ┃┃┓┃┃┣┛┣ ┗┓                                 #
#                                ┻ ┻┗┛┗┛┛╰┗┛┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#      Source plots and image checks for Supplementary Figures S1 to S17       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Map the original plots to Supplementary Figures S1–S17
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Order the PDFs by figure number across Steps 12–15
# S4 shows six profiles. S6 shows outcomes for the five-profile solution.
public_figure_files <- function(root) {
  paths <- c(
    file.path("Step12_LPA_and_Auxiliary_Analyses", c(
      "4.Step12_2_Profiles_Bars.pdf",
      "5.Step12_3_Profiles_Bars.pdf",
      "6.Step12_4_Profiles_Bars.pdf",
      "8.Step12_6_Profiles_Bars.pdf",
      "9.Step12_7_Profiles_Bars.pdf",
      "11.Step12_5_Profiles_Engagement_WAMI_Z.pdf"
    )),
    file.path("Step13_Joint_GGM_on_JC_WAMI_UWES", c(
      "10.Step13_Raw_Score_Distributions.pdf",
      "12.Step13_NPN_Score_Distributions.pdf",
      "32.Step13_Centrality.pdf"
    )),
    file.path("Step14_Joint_GGM_Bootstrap_and_Stability", c(
      "16.Step14_Edge_Accuracy.pdf",
      "14.Step14_Edge_Differences.pdf",
      "3.Step14_Case_EI_Stability.pdf",
      "11.Step14_EI_Differences.pdf"
    )),
    file.path("Step15_Joint_GGM_Bridge_Nodes", c(
      "6.Step15_Bridge_Network_Predictability.pdf",
      "12.Step15_Bridge_EI_Case_Stability.pdf",
      "16.Step15_Bridge_EI_Bootstrap_Intervals.pdf",
      "19.Step15_Bridge_EI_Difference_Tests.pdf"
    ))
  )

  # 1.2 Assign the same figure identifiers used in the verification record
  setNames(file.path(root, paths), paste0("F", seq_along(paths)))
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 2. Locate a Fontconfig configuration on macOS
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 2.1 Search the standard Homebrew and system directories first
# Figures S7–S17 use Helvetica without embedding the font.
figure_macos_fonts <- function() {
  locations <- c("/opt/homebrew/etc/fonts/fonts.conf",
                 "/usr/local/etc/fonts/fonts.conf", "/etc/fonts/fonts.conf")
  present <- locations[file.exists(locations)]
  if (length(present)) return(present[[1L]])

  # 2.2 Create a temporary fallback that searches the macOS font directories
  path <- tempfile("plot-fonts-", fileext = ".conf")
  writeLines(c(
    '<?xml version="1.0"?>', '<fontconfig>',
    '<dir>/System/Library/Fonts</dir>', '<dir>/Library/Fonts</dir>',
    '<dir>~/Library/Fonts</dir>',
    '<cachedir prefix="xdg">fontconfig</cachedir>', '</fontconfig>'
  ), path)
  path
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. Check page boundaries, label coverage and raster dimensions
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Render each single-page PDF at 72 dpi to match PDF point coordinates
figure_proof <- function(pdf, id) {
  if (pdftools::pdf_info(pdf)$pages != 1L) stop(id, " must be a one-page PDF.")
  img <- pdftools::pdf_render_page(pdf, page = 1L, dpi = 72)
  ink <- which(img[1L, , ] < as.raw(240L), arr.ind = TRUE)
  size <- dim(img)[2:3]

  # 3.2 Reject blank proofs or marks touching a page boundary
  if (!nrow(ink) || min(ink) <= 1L ||
      any(c(max(ink[, 1L]), max(ink[, 2L])) >= size)) {
    stop(id, " is blank or touches a page edge.")
  }

  # 3.3 Check whether the rendered extent covers the outer text labels
  labels <- pdftools::pdf_data(pdf)[[1L]]
  if (!nrow(labels) || min(ink[, 1L]) > min(labels$x) + 8 ||
      max(ink[, 1L]) < max(labels$x + labels$width) - 8 ||
      min(ink[, 2L]) > min(labels$y) + 8 ||
      max(ink[, 2L]) < max(labels$y + labels$height) - 8) {
    stop(id, " is missing plot labels. Check Poppler, Fontconfig and ",
         "the Helvetica substitute (e.g. Nimbus Sans on Linux).")
  }
  size
}

# 3.4 Verify the PNG signature and read the width and height in pixels
figure_png_size <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  header <- readBin(con, "raw", n = 16L)
  if (length(header) != 16L ||
      !identical(header[1:8], as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))) ||
      rawToChar(header[13:16]) != "IHDR") stop("Invalid PNG: ", path)
  readBin(con, "integer", n = 2L, size = 4L, endian = "big")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4. Render one image per figure for both publication formats
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1 Preserve any existing font configuration and require PNG support
public_figures <- function(root, dest) {
  if (identical(Sys.info()[["sysname"]], "Darwin") &&
      !nzchar(Sys.getenv("FONTCONFIG_FILE"))) {
    Sys.setenv(FONTCONFIG_FILE = figure_macos_fonts())
    on.exit(Sys.unsetenv("FONTCONFIG_FILE"), add = TRUE)
  }
  cfg <- pdftools::poppler_config()
  if (!isTRUE(cfg$can_render) || !isTRUE(cfg$has_pdf_data) ||
      !"png" %in% cfg$supported_image_formats) {
    stop("Install pdftools with Poppler PNG rendering and pdf_data support.")
  }

  # 4.2 Check the complete set of source PDFs before conversion
  src <- public_figure_files(root)
  if (any(!file.exists(src))) {
    stop("Missing plot: ", src[which(!file.exists(src))[1L]])
  }
  if (!dir.exists(dest) && !dir.create(dest, recursive = TRUE)) {
    stop("Cannot create the temporary plot directory.")
  }
  sizes <- lapply(names(src), function(id) figure_proof(src[[id]], id))

  # 4.3 Escape percent signs in the filename pattern used by pdftools
  render <- function(i) {
    tmp <- tempfile("render-", tmpdir = dest)
    pattern <- paste0(gsub("%", "%%", tmp, fixed = TRUE), "-%d.%s")

    # 4.4 Render at 300 dpi and check the dimensions against the proof
    image <- pdftools::pdf_convert(
      src[[i]], format = "png", pages = 1L, filenames = pattern,
      dpi = 300, antialias = TRUE, verbose = FALSE
    )[[1L]]
    on.exit(unlink(image))
    dims <- figure_png_size(image)
    if (length(dims) != 2L || any(abs(dims - sizes[[i]] * 300 / 72) > 1)) {
      stop("Unexpected raster dimensions for Figure S", i)
    }

    # 4.5 Stage each PNG by figure number and calculate its SHA-256 digest
    out <- file.path(dest, sprintf("S%02d.png", i))
    if (!file.rename(image, out)) stop("Cannot stage Figure S", i)
    digest::digest(file = out, algo = "sha256", serialize = FALSE)
  }

  # 4.6 Return the named digests and report the Poppler version
  hashes <- setNames(vapply(seq_along(src), render, ""), names(src))
  message("Rendered 17 verified single-page plots at 300 dpi (Poppler ",
          cfg$version, ").")
  invisible(hashes)
}
