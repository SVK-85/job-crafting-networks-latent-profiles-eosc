#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                            ┓ ┏┏┓┳┓┳┓  ┏┳┓┏┓┏┓┏┳┓                             #
#                            ┃┃┃┃┃┣┛┃┃   ┃ ┣ ┗┓ ┃                              #
#                            ┗┻┛┗┛┛╰┻┛   ┻ ┗┛┗┛ ┻                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Regression tests for missing Word note parts and separators          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Prepare an isolated copy of the Word package
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Load the same package checks used during document generation
source("R/frontiers.R", encoding = "UTF-8")
source("R/frontiers-check.R", encoding = "UTF-8")

# 1.2 Validate the unmodified Word file before testing damaged copies
test_package <- function() {
  path <- "_output/supplementary.docx"
  front_verify_word(path)

  # 1.3 Extract the document and its relationships into temporary storage
  root <- tempfile("word-parts-")
  stopifnot(dir.create(root, mode = "0700"))
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = root)
  wd <- file.path(root, "word")
  doc <- xml2::read_xml(file.path(wd, "document.xml"))
  rel <- xml2::read_xml(file.path(wd, "_rels", "document.xml.rels"))
  targets <- xml2::xml_children(rel)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Check that broken endnote references trigger an error
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Require an error that identifies the expected endnote part
  check <- function(links = targets) front_check_parts(root, doc, links)
  reject <- function(links = targets) {
    err <- tryCatch({
      check(links)
      NULL
    }, error = identity)
    if (!inherits(err, "error") ||
        !grepl("/word/endnotes.xml", conditionMessage(err), fixed = TRUE)) {
      stop("The Word package test failed to catch a missing endnote part.")
    }
  }

  # 2.2 Confirm that the intact package passes before removing a link
  check()
  reject(targets[xml2::xml_attr(targets, "Target") != "endnotes.xml"])

  # 2.3 Delete the endnote file while retaining its relationship
  part <- file.path(wd, "endnotes.xml")
  endnotes <- xml2::read_xml(part)
  unlink(part)
  reject()

  # 2.4 Restore the file without the continuation separator
  xml2::xml_remove(xml2::xml_find_first(endnotes, "//w:endnote[@w:id='0']"))
  xml2::write_xml(endnotes, part)
  reject()
  message("PASS: missing relationship, part and separator rejected.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3. START | Test the endnote checks
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1 Run all three rejection tests on the disposable copy
test_package()
