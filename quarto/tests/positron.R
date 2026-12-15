#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┓┏┓┳┏┳┓┳┓┏┓┓ ┏                               #
#                              ┃┃┃┃┗┓┃ ┃ ┣┛┃┃┃╲┃                               #
#                              ┣┛┗┛┗┛┻ ┻ ┛╰┗┛┛ ┗                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       Full build and independent verification in the Positron terminal       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Check the Positron project and test options
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
local({
  # 1.1 Require the project directory containing both WriteR and Quarto
  files <- c("WriteR.R", "manuscript.qmd", "supplementary.qmd")
  if (!all(file.exists(files))) {
    stop("Open the folder containing WriteR.R as the Positron project.")
  }

  # 1.2 Use the R installation of the current session to start each test
  runner <- file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  )

  # 1.3 Accept the optional Word test and EOSC export path
  args <- commandArgs(trailingOnly = TRUE)
  if (any(args != "--word" & !startsWith(args, "--eosc="))) {
    stop("Use Rscript tests/positron.R [--word] [--eosc=PATH].")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. START | Build and verify the manuscript and supplement
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Run the full build and an offline check of all four outputs
  for (mode in c("all", "check")) {
    # 2.2 Supply the EOSC path only when generating the documents
    extra <- if (mode == "all") shQuote(args[startsWith(args, "--eosc=")])
    status <- system2(runner, c("--vanilla", "WriteR.R", mode, extra))
    if (status != 0L)
      stop("WriteR.R ", mode, " failed with exit status ", status)
  }

  # 2.3 Test pagination in Microsoft Word when requested
  if ("--word" %in% args) {
    status <- system2(runner, c("--vanilla", "tests/word-pages.R", "word"))
    if (status != 0L) stop("The Microsoft Word pagination test failed.")
  }
  message("PASS: Positron workflow test completed.")
})
