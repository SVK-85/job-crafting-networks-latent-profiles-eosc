#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                  ┓ ┏┏┓┳┓┳┓                                   #
#                                  ┃┃┃┃┃┣┛┃┃                                   #
#                                  ┗┻┛┗┛┛╰┻┛                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Editable Word paragraphs, tables, figures and references           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Build editable Word paragraphs from the approved styles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the character and paragraph styles from the layout
front_word <- function(layout) {
  formats <- layout$formats
  font <- '<w:rFonts w:eastAsia="Times New Roman" w:cs="Times New Roman"/>'
  # 1.2 Preserve spaces and encode line breaks as Word elements
  text_xml <- function(s) {
    pieces <- strsplit(paste0(s, "\u0001"), "\n", fixed = TRUE)[[1]]
    pieces <- sub("\u0001$", "", pieces)
    xml <- ifelse(nzchar(pieces), paste0('<w:t xml:space="preserve">',
                                       front_escape(pieces), '</w:t>'), "")
    paste(xml, collapse = "<w:br/>")
  }

  # 1.3 Apply hyperlink, emphasis, size and script properties to each run
  run <- function(s, style = character(), small = FALSE) {
    prop <- paste0(
      if ("link" %in% style)
        '<w:rStyle w:val="Collegamentoipertestuale"/>' else "",
      font, if ("b" %in% style) "<w:b/>" else "",
      if ("i" %in% style) "<w:i/>" else "",
      if (small) '<w:sz w:val="21"/><w:szCs w:val="21"/>' else "",
      if ("sup" %in% style) '<w:vertAlign w:val="superscript"/>' else "",
      if ("sub" %in% style) '<w:vertAlign w:val="subscript"/>' else ""
    )
    paste0("<w:r><w:rPr>", prop, "</w:rPr>", text_xml(s), "</w:r>")
  }
  rich <- function(s, small = FALSE) {
    front_join(front_parts(s), function(x) run(x$text, x$style, small))
  }

  # 1.4 Anchor each paragraph to its named bookmarks
  marks <- unlist(layout$bookmarks, use.names = FALSE)
  paragraph <- function(key, xml) {
    style <- formats$paragraph[[layout$blocks[[key]]]]
    keys <- unlist(layout$bookmarks[[key]], use.names = FALSE)
    ids <- match(keys, marks) - 1L
    start <- end <- ""
    if (length(keys)) {
      start <- paste(
        sprintf('<w:bookmarkStart w:id="%d" w:name="%s"/>', ids, keys),
        collapse = ""
      )
      end <- paste(sprintf('<w:bookmarkEnd w:id="%d"/>', ids), collapse = "")
    }
    paste0("<w:p>", style, start, xml, end, "</w:p>")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Construct table grids and editable cells
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Set column widths in twips and select the table style
  table_xml <- function(i, rows) {
    spec <- layout$tables[[paste0("T", i)]]
    widths <- unlist(spec$column_twips)
    grid <- paste0('<w:gridCol w:w="', widths, '"/>', collapse = "")
    properties <- sub(
      "%INDEX%", as.character(i), formats$table[[spec$table_style]],
      fixed = TRUE
    )
    stopifnot(length(rows) == length(spec$row_styles))
    # 2.2 Match each row to its cell styles and span full-width headings
    tr <- front_join(seq_along(rows), function(j) {
      row <- rows[[j]]
      codes <- layout$row_styles[[spec$row_styles[[j]]]]
      stopifnot(length(row) + 1L == length(codes))
      cells <- front_join(seq_along(row), function(k) {
        spec_cell <- layout$cell_styles[[codes[[k + 1L]]]]
        width <- if (length(row) == 1L) sum(widths) else widths[k]
        border <- sub(
          "%WIDTH%", as.character(width), formats$cell[[spec_cell[[1L]]]],
          fixed = TRUE
        )
        style <- formats$cell_paragraph[[spec_cell[[2L]]]]
        # 2.3 Render each text segment with its assigned run properties
        text <- front_join(front_segments(row[k], spec_cell), function(s) {
          paste0("<w:r>", formats$run[[s$style]], text_xml(s$text), "</w:r>")
        })
        paste0("<w:tc>", border, "<w:p>", style, text, "</w:p></w:tc>")
      })
      paste0("<w:tr>", formats$row[[codes[[1L]]]], cells, "</w:tr>")
    })
    paste0(
      "<w:tbl>", properties, "<w:tblGrid>", grid, "</w:tblGrid>", tr,
      "</w:tbl>"
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Embed the figures as inline drawings
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Read the figure dimensions in English Metric Units (EMUs)
  drawing <- function(i, title) {
    size <- layout$figure_dimensions_emu[[i]]
    wh <- sprintf(' cx="%d" cy="%d"', size[[1L]], size[[2L]])
    # 3.2 Set the drawing size and derive its description from the title
    paste0(
      "<w:r><w:rPr>", font, '<w:noProof/><w:sz w:val="4"/></w:rPr><w:drawing>',
      '<wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent', wh, '/>',
      '<wp:effectExtent l="0" t="0" r="0" b="0"/>',
      '<wp:docPr id="', 2L * i, '" name="Figure S', i, '" descr="',
      front_escape(sub("[.]$", "", title)), '"/><wp:cNvGraphicFramePr/>',
      # 3.3 Bind each picture to its image relationship in the Word package
      paste0(
        '<a:graphic xmlns:a="',
        'http://schemas.openxmlformats.org/drawingml/2006/main">'
      ),
      paste0(
        '<a:graphicData uri="',
        'http://schemas.openxmlformats.org/drawingml/2006/picture">'
      ),
      paste0(
        '<pic:pic xmlns:pic="',
        'http://schemas.openxmlformats.org/drawingml/2006/picture">'
      ),
      '<pic:nvPicPr><pic:cNvPr id="', 2L * i + 1L, '" name="S', i, '.png"/>',
      '<pic:cNvPicPr><a:picLocks noChangeAspect="1" noChangeArrowheads="1"/>',
      '</pic:cNvPicPr></pic:nvPicPr><pic:blipFill><a:blip r:embed="axImage',
      i, '"/>',
      paste0(
        '<a:stretch><a:fillRect/></a:stretch></pic:blipFill>',
        '<pic:spPr bwMode="auto">'
      ),
      '<a:xfrm><a:off x="0" y="0"/><a:ext', wh, '/></a:xfrm>',
      '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:noFill/>',
      '<a:ln w="9525"><a:noFill/><a:headEnd/><a:tailEnd/></a:ln></pic:spPr>',
      '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>'
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Compose the blocks in the Word document
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Write the supplement title, table captions, cells and notes
  list(
    title = function(text) paragraph("title", run(text)),
    table = function(i, spec, rows) {
      id <- paste0("T", i)
      header <- paste0(
        run(front_label("Table", i), "b"), run(paste0(" ", spec$title))
      )
      notes <- front_join(seq_along(spec$notes), function(j) {
        paragraph(
          paste0(id, "n", j), rich(spec$notes[[j]], i %in% c(21, 22, 24))
        )
      })
      paste0(paragraph(id, header), table_xml(i, rows), notes)
    },
    # 4.2 Place each caption and note below its figure
    figure = function(i, spec) {
      id <- paste0("F", i)
      # 4.3 Preserve the bookmark at the start of the Figure S8 color key
      # Word uses this boundary when justifying the note.
      anchor <- layout$inline_anchors[[id]]
      note <- rich(spec$note)
      if (!is.null(anchor)) {
        pos <- regexpr(anchor$before, spec$note, fixed = TRUE)[[1]]
        stopifnot(pos > 0L)
        note <- paste0(rich(substr(spec$note, 1L, pos - 1L)),
                       '<w:bookmarkStart w:id="1000" w:name="',
                       anchor$id, '"/>',
                       '<w:bookmarkEnd w:id="1000"/>',
                       rich(substring(spec$note, pos)))
      }
      caption <- paste0(run(front_label("Figure", i), "b"),
                        run(paste0(" ", spec$title, " ")), note)
      paste0(paragraph(paste0(id, "image"), drawing(i, spec$title)),
             paragraph(id, caption))
    },
    # 4.4 Link each reference to its bookmark and external URL
    references = function(entries) {
      bibliography <- front_join(seq_along(entries), function(j) {
        item <- entries[[j]]
        key <- paste0("B", j)
        stopifnot(paste0("ref-", item$key) %in% unlist(layout$bookmarks[[key]]))
        paragraph(key, paste0(
          run(item$before), run(item$italic, "i"), run(item$after),
          '<w:hyperlink r:id="axLink', j, '">',
          run(item$label, "link"), '</w:hyperlink>'
        ))
      })
      paste0(paragraph("references", run("References")), bibliography)
    }
  )
}
