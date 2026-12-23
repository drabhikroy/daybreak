# Manuscript export: file writers ------------------------------------------
#
# Each writer here takes the list built by build_manuscript() and lays it out
# for one kind of file. None of them formats a number or words a sentence.
#
# Word files are assembled directly from their XML parts and PDF pages are set
# with R's own graphics, so neither needs Pandoc or TeX. Daybreak is often
# opened from Finder, where neither of those can be found.

# HTML ---------------------------------------------------------------------

html_text <- function(x) {
  x <- gsub("&", "&amp;", enc2utf8(as.character(x)), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

runs_html <- function(x) {
  paste(vapply(x, function(r) {
    text <- html_text(r$t)
    if (r$v %in% c("sup", "sub")) text <- sprintf("<%s>%s</%s>", r$v, text, r$v)
    if (isTRUE(r$i)) text <- sprintf("<i>%s</i>", text)
    if (isTRUE(r$b)) text <- sprintf("<b>%s</b>", text)
    text
  }, character(1)), collapse = "")
}

MS_SERIF <- "'Times New Roman', Times, serif"

# Styles are written on each element because a word processor keeps inline
# styles when a table is pasted and throws a stylesheet away.
manuscript_html_body <- function(document, figure_data = NULL) {
  style <- document$style
  line <- min(style$spacing, 1.6)
  p_style <- function(size, side = "left", extra = "") {
    sprintf("margin:0 0 6pt 0;font-family:%s;font-size:%spt;line-height:%s;text-align:%s;color:#000;%s", MS_SERIF, size, line, side, extra)
  }
  paragraph <- function(content, css) sprintf("<p style=\"%s\">%s</p>", css, runs_html(content))
  caption <- function(block) {
    size <- if (style$id == "ieee") 8 else style$size
    vapply(block$caption$lines, function(l) paragraph(l, p_style(size, block$caption$side)), character(1))
  }
  edge <- if (style$double_rule) "3px double #000" else "1px solid #000"
  out <- vapply(document$blocks, function(block) {
    html <- switch(block$type,
      subheading = sprintf("<h3 style=\"%s\">%s</h3>", p_style(style$size, "left", "margin-top:10pt;font-weight:normal;"), runs_html(block$runs)),
      heading = sprintf("<h2 style=\"%s\">%s</h2>", p_style(style$size, block$side %||% style$heading_align, "margin-top:12pt;font-weight:normal;"), runs_html(block$runs)),
      paragraph = paragraph(block$runs, p_style(style$size, "left", sprintf("text-indent:%sin;", style$indent))),
      reference = paragraph(block$runs, p_style(style$size, "left", "padding-left:0.5in;text-indent:-0.5in;overflow-wrap:anywhere;")),
      table = {
        cell <- function(tag, content, side, border, bold = FALSE) {
          sprintf("<%s%s style=\"%s;padding:3pt 6pt;text-align:%s;font-family:%s;font-size:%spt;font-weight:%s;color:#000;vertical-align:%s\">%s</%s>",
                  tag, if (tag == "th") " scope=\"col\"" else "", border, side, MS_SERIF, style$table_size, if (bold) "bold" else "normal",
                  if (tag == "th") "bottom" else "top", runs_html(content), tag)
        }
        align_of <- function(n, head = FALSE) if (n == 1L || !block$numeric[n]) "left" else if (head && style$body_align == "center") "center" else style$body_align
        plain <- "border:0"
        head <- vapply(seq_along(block$headers), function(n) {
          cell("th", block$headers[[n]], align_of(n, TRUE), sprintf("border:0;border-top:%s;border-bottom:1px solid #000", edge), style$head_bold)
        }, character(1))
        rows <- vapply(seq_len(block$rows), function(r) {
          border <- if (r == block$rows) sprintf("border:0;border-bottom:%s", edge) else plain
          paste0("<tr>", paste(vapply(seq_along(block$cells), function(n) cell("td", block$cells[[n]][[r]], align_of(n), border), character(1)), collapse = ""), "</tr>")
        }, character(1))
        table <- sprintf("<table style=\"border-collapse:collapse;margin:0 0 6pt 0;%s\"><thead><tr>%s</tr></thead><tbody>%s</tbody></table>",
                         if (style$id == "ieee") "margin-left:auto;margin-right:auto;" else "min-width:60%;", paste(head, collapse = ""), paste(rows, collapse = ""))
        notes <- vapply(block$note, function(n) paragraph(n, p_style(max(style$table_size - 1, 8))), character(1))
        paste(c(caption(block), table, notes), collapse = "\n")
      },
      figure = {
        address <- figure_data[[as.character(block$number)]]
        image <- if (is.null(address)) "" else sprintf("<img src=\"%s\" alt=\"%s\" style=\"width:%sin;max-width:100%%;height:auto;display:block;margin:0 auto 6pt auto\">",
                                                             address, html_text(block$alt), block$width)
        paste(if (block$caption$above) c(caption(block), image) else c(image, caption(block)), collapse = "\n")
      })
    sprintf("<div style=\"margin:0 0 16pt 0\">%s</div>", html)
  }, character(1))
  paste(out, collapse = "\n")
}

# One figure for a single result, and one per result for a collection.
manuscript_figures <- function(document) Filter(function(b) identical(b$type, "figure"), document$blocks)

# The picture is embedded in the page itself, so an HTML file can be moved or
# sent without a folder of images beside it.
manuscript_figure_uri <- function(document, dpi = 300) {
  figures <- manuscript_figures(document)
  out <- lapply(figures, function(block) {
    path <- tempfile(fileext = ".png")
    on.exit(unlink(path), add = TRUE)
    suppressWarnings(ggplot2::ggsave(path, block$plot, width = block$width, height = block$height, dpi = dpi, bg = "white"))
    paste0("data:image/png;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(path, "raw", file.size(path)))))
  })
  stats::setNames(out, vapply(figures, function(b) as.character(b$number), character(1)))
}

write_manuscript_html <- function(document, path) {
  title <- html_text(document$title)
  writeLines(c("<!DOCTYPE html>", "<html lang=\"en\">", "<head>", "<meta charset=\"utf-8\">",
               "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
               sprintf("<title>%s</title>", title), "</head>",
               "<body style=\"background:#fff;max-width:6.5in;margin:1in auto;padding:0 12px\">",
               manuscript_html_body(document, manuscript_figure_uri(document)), "</body>", "</html>"), path, useBytes = TRUE)
  invisible(path)
}

# LaTeX --------------------------------------------------------------------

# Characters the usual LaTeX fonts lack, with the commands that produce them.
# Replacement happens after escaping, so the dollar signs added here survive.
LATEX_SYMBOLS <- c(
  "\u2212" = "$-$", "\u00d7" = "$\\times$", "\u00b2" = "$^{2}$", "\u03c7" = "$\\chi$", "\u03c9" = "$\\omega$", "\u03b7" = "$\\eta$",
  "\u03b1" = "$\\alpha$", "\u03b2" = "$\\beta$", "\u03ba" = "$\\kappa$", "\u03b5" = "$\\varepsilon$", "\u03c4" = "$\\tau$",
  "\u221e" = "$\\infty$", "\u00a0" = "~", "\u2019" = "'", "\u2003" = "\\quad ", "<" = "$<$", ">" = "$>$"
)

runs_latex <- function(x) {
  paste(vapply(x, function(r) {
    text <- escape_latex(r$t)
    for (symbol in names(LATEX_SYMBOLS)) text <- gsub(symbol, LATEX_SYMBOLS[[symbol]], text, fixed = TRUE)
    if (r$v == "sup") text <- sprintf("\\textsuperscript{%s}", text)
    if (r$v == "sub") text <- sprintf("\\textsubscript{%s}", text)
    if (isTRUE(r$i)) text <- sprintf("\\textit{%s}", text)
    if (isTRUE(r$b)) text <- sprintf("\\textbf{%s}", text)
    text
  }, character(1)), collapse = "")
}

# The figure travels beside the source as a PDF, so this returns a folder
# listing when there is one and a single file when there is not.
manuscript_latex <- function(document) {
  style <- document$style
  set_side <- function(side, content) {
    switch(side, center = sprintf("{\\centering %s\\par}", content), sprintf("{\\noindent %s\\par}", content))
  }
  caption <- function(block) vapply(block$caption$lines, function(l) set_side(block$caption$side, runs_latex(l)), character(1))
  rule <- if (style$double_rule) c("\\hline\\hline", "\\hline", "\\hline\\hline") else c("\\toprule", "\\midrule", "\\bottomrule")
  body <- unlist(lapply(document$blocks, function(block) {
    switch(block$type,
      heading = c("", sprintf("\\section*{%s%s}", if (identical(block$side %||% style$heading_align, "center")) "\\centering " else "", runs_latex(block$runs))),
      subheading = c("", sprintf("\\subsection*{%s}", runs_latex(block$runs))),
      paragraph = c(runs_latex(block$runs), ""),
      reference = c(sprintf("{\\noindent\\hangindent=0.5in\\hangafter=1\\sloppy %s\\par}", runs_latex(block$runs)), ""),
      table = {
        letters <- ifelse(seq_along(block$headers) == 1L | !block$numeric, "l", substr(style$body_align, 1, 1))
        rows <- vapply(seq_len(block$rows), function(r) paste0(paste(vapply(block$cells, function(k) runs_latex(k[[r]]), character(1)), collapse = " & "), " \\\\"), character(1))
        heads <- vapply(block$headers, function(h) runs_latex(if (style$head_bold) restyle_runs(h, b = TRUE) else h), character(1))
        c("", "\\begin{singlespace}", caption(block), "\\nopagebreak\\smallskip",
          # Wide tables shrink to the line. Narrow ones keep their own size.
          "\\noindent\\begin{adjustbox}{max width=\\linewidth}", sprintf("\\begin{tabular}{@{}%s@{}}", paste(letters, collapse = "")), rule[1],
          paste0(paste(heads, collapse = " & "), " \\\\"), rule[2], rows, rule[3], "\\end{tabular}", "\\end{adjustbox}", "",
          vapply(block$note, function(n) set_side("left", paste0("\\footnotesize ", runs_latex(n))), character(1)), "\\end{singlespace}", "\\bigskip")
      },
      figure = {
        image <- sprintf("{\\centering\\includegraphics[width=\\linewidth]{figure-%d.pdf}\\par}", block$number)
        c("", "\\begin{singlespace}", if (block$caption$above) c(caption(block), image) else c(image, caption(block)), "\\end{singlespace}", "\\bigskip")
      })
  }))
  c(sprintf("\\documentclass[%dpt]{article}", if (style$size >= 12) 12L else 10L), "\\usepackage[T1]{fontenc}", "\\usepackage[utf8]{inputenc}",
    "\\usepackage{mathptmx}", "\\usepackage[margin=1in]{geometry}", "\\usepackage{booktabs}", "\\usepackage{graphicx}", "\\usepackage{adjustbox}",
    "\\usepackage{setspace}", "\\usepackage{fancyhdr}", "\\pagestyle{fancy}", "\\fancyhf{}", "\\renewcommand{\\headrulewidth}{0pt}",
    sprintf("\\rhead{%s\\thepage}", if (style$id == "mla" && nzchar(document$author)) paste0(escape_latex(document$author), " ") else ""),
    sprintf("\\setlength{\\parindent}{%sin}", style$indent), sprintf("\\setstretch{%s}", if (style$spacing >= 2) "1.67" else "1.05"),
    "\\begin{document}", body, "\\end{document}")
}

# Word ---------------------------------------------------------------------

xml_text <- function(x) {
  # Control characters are not legal in XML, and one in a category label would
  # stop Word from opening the file.
  html_text(gsub("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", "", enc2utf8(as.character(x)), perl = TRUE))
}

runs_docx <- function(x, size = NULL) {
  paste(vapply(x, function(r) {
    properties <- paste0(if (isTRUE(r$b)) "<w:b/>", if (isTRUE(r$i)) "<w:i/>",
                         if (!is.null(size)) sprintf("<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/>", round(2 * size), round(2 * size)),
                         if (r$v == "sup") "<w:vertAlign w:val=\"superscript\"/>", if (r$v == "sub") "<w:vertAlign w:val=\"subscript\"/>")
    sprintf("<w:r>%s<w:t xml:space=\"preserve\">%s</w:t></w:r>", if (length(properties) && nzchar(properties)) paste0("<w:rPr>", properties, "</w:rPr>") else "", xml_text(r$t))
  }, character(1)), collapse = "")
}

docx_paragraph <- function(content, style_id, side = NULL, size = NULL, extra = "") {
  # The order of these elements is fixed by the schema, and Word reports a
  # damaged file when it is not followed.
  sprintf("<w:p><w:pPr><w:pStyle w:val=\"%s\"/>%s%s</w:pPr>%s</w:p>", style_id, extra,
          if (is.null(side)) "" else sprintf("<w:jc w:val=\"%s\"/>", side), runs_docx(content, size))
}

# Word needs a width for every column. Left to work them out itself, it gives a
# column of p-values as much room as a column of names.
docx_table <- function(block, style) {
  columns <- length(block$headers)
  # Past eight columns a letter page runs out of room at full size.
  size <- if (columns > 10L) min(style$table_size, 8) else if (columns > 8L) min(style$table_size, 9) else style$table_size
  border <- function(side, kind) sprintf("<w:%s w:val=\"%s\" w:sz=\"%d\" w:space=\"0\" w:color=\"000000\"/>", side, kind, if (kind == "double") 4L else 6L)
  outer <- if (style$double_rule) "double" else "single"
  align_of <- function(n) if (n == 1L || !block$numeric[n]) "left" else style$body_align
  # Column widths follow the longest entry in each column, measured in
  # characters, and always add up to the text width of the page.
  longest <- vapply(seq_len(columns), function(n) {
    words <- unlist(strsplit(runs_plain(block$headers[[n]]), " ", fixed = TRUE))
    max(nchar(c(words, vapply(block$cells[[n]], runs_plain, character(1)))), 3L)
  }, numeric(1))
  share <- pmin(longest, 34) + 2
  widths <- round(9360 * share / sum(share))
  cell <- function(content, n, borders, bold = FALSE, keep = TRUE) {
    if (bold) content <- restyle_runs(content, b = TRUE)
    sprintf("<w:tc><w:tcPr><w:tcW w:w=\"%d\" w:type=\"dxa\"/>%s%s</w:tcPr>%s</w:tc>", widths[n],
            if (nzchar(borders)) paste0("<w:tcBorders>", borders, "</w:tcBorders>") else "",
            if (bold || grepl("top", borders)) "<w:vAlign w:val=\"bottom\"/>" else "",
            docx_paragraph(content, "TableText", align_of(n), size, if (keep) "<w:keepNext/>" else ""))
  }
  head <- paste(vapply(seq_len(columns), function(n) cell(block$headers[[n]], n, paste0(border("top", outer), border("bottom", "single")), style$head_bold), character(1)), collapse = "")
  short <- block$rows <= 20L
  rows <- vapply(seq_len(block$rows), function(r) {
    borders <- if (r == block$rows) border("bottom", outer) else ""
    paste0("<w:tr><w:trPr><w:cantSplit/></w:trPr>",
           paste(vapply(seq_len(columns), function(n) cell(block$cells[[n]][[r]], n, borders, keep = short), character(1)), collapse = ""), "</w:tr>")
  }, character(1))
  paste0("<w:tbl><w:tblPr><w:tblW w:w=\"9360\" w:type=\"dxa\"/><w:tblLayout w:type=\"fixed\"/>",
         "<w:tblCellMar><w:left w:w=\"70\" w:type=\"dxa\"/><w:right w:w=\"70\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr><w:tblGrid>",
         paste(sprintf("<w:gridCol w:w=\"%d\"/>", widths), collapse = ""), "</w:tblGrid>",
         "<w:tr><w:trPr><w:cantSplit/><w:tblHeader/></w:trPr>", head, "</w:tr>", paste(rows, collapse = ""), "</w:tbl>")
}

# The formatting lives in named styles, so an author can change every table
# title at once in Word instead of one at a time.
docx_styles <- function(style) {
  line <- function(x) as.integer(round(240 * x))
  define <- function(id, name, paragraph, text = "", based = TRUE, default = FALSE) {
    sprintf("<w:style w:type=\"paragraph\"%s w:styleId=\"%s\"><w:name w:val=\"%s\"/>%s<w:qFormat/><w:pPr>%s</w:pPr><w:rPr>%s</w:rPr></w:style>",
            if (default) " w:default=\"1\"" else "", id, name, if (based) "<w:basedOn w:val=\"Normal\"/>" else "", paragraph, text)
  }
  spacing <- function(x, after = 0L) sprintf("<w:spacing w:before=\"0\" w:after=\"%d\" w:line=\"%d\" w:lineRule=\"auto\"/>", after, line(x))
  half <- as.integer(2 * style$size)
  small <- if (style$id == "ieee") 16L else half
  paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:docDefaults><w:rPrDefault><w:rPr>",
    "<w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\" w:eastAsia=\"Times New Roman\" w:cs=\"Times New Roman\"/>",
    sprintf("<w:sz w:val=\"%d\"/><w:szCs w:val=\"%d\"/><w:lang w:val=\"en-US\"/>", half, half), "</w:rPr></w:rPrDefault></w:docDefaults>",
    define("Normal", "Normal", spacing(style$spacing), based = FALSE, default = TRUE),
    define("BodyText", "Body Text", paste0(spacing(style$spacing), sprintf("<w:ind w:firstLine=\"%d\"/>", as.integer(1440 * style$indent)))),
    define("Heading1", "heading 1", paste0("<w:keepNext/>", spacing(style$spacing), sprintf("<w:jc w:val=\"%s\"/><w:outlineLvl w:val=\"0\"/>", style$heading_align))),
    define("Heading2", "heading 2", paste0("<w:keepNext/>", spacing(style$spacing), "<w:jc w:val=\"left\"/><w:outlineLvl w:val=\"1\"/>")),
    define("Caption", "caption", paste0("<w:keepNext/>", spacing(if (style$spacing > 1.5) 2 else 1.1)), sprintf("<w:sz w:val=\"%d\"/>", small)),
    define("FigureCaption", "Figure Caption", spacing(if (style$spacing > 1.5) 2 else 1.1), sprintf("<w:sz w:val=\"%d\"/>", small)),
    define("TableText", "Table Text", "<w:spacing w:before=\"30\" w:after=\"30\" w:line=\"240\" w:lineRule=\"auto\"/>"),
    define("TableNote", "Table Note", "<w:spacing w:before=\"60\" w:after=\"240\" w:line=\"240\" w:lineRule=\"auto\"/>"),
    define("Reference", "Reference", paste0(spacing(style$spacing), "<w:ind w:left=\"720\" w:hanging=\"720\"/>")),
    "</w:styles>")
}

# A Word file is a ZIP of XML parts. These are the fewest that Word accepts for
# a page with a header, one picture, and named styles.
write_manuscript_docx <- function(document, path) {
  style <- document$style
  folder <- tempfile("daybreak-docx-")
  dir.create(file.path(folder, "word", "_rels"), recursive = TRUE)
  dir.create(file.path(folder, "word", "media"))
  dir.create(file.path(folder, "_rels"))
  dir.create(file.path(folder, "docProps"))
  target <- file.path(normalizePath(dirname(path), mustWork = TRUE), basename(path))
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  put <- function(text, ...) writeLines(enc2utf8(paste(text, collapse = "")), file.path(folder, ...), useBytes = TRUE)
  figures <- manuscript_figures(document)
  for (figure in figures) {
    suppressWarnings(ggplot2::ggsave(file.path(folder, "word", "media", sprintf("figure%d.png", figure$number)), figure$plot, width = figure$width, height = figure$height, dpi = 300, bg = "white"))
  }
  caption <- function(block, id) {
    paste(vapply(block$caption$lines, function(l) docx_paragraph(l, id, block$caption$side), character(1)), collapse = "")
  }
  body <- vapply(document$blocks, function(block) {
    switch(block$type,
      heading = docx_paragraph(block$runs, "Heading1", block$side),
      subheading = docx_paragraph(block$runs, "Heading2"),
      paragraph = docx_paragraph(block$runs, "BodyText"),
      reference = docx_paragraph(block$runs, "Reference"),
      table = paste0(caption(block, "Caption"), docx_table(block, style),
                     # Two tables with nothing between them are merged by Word,
                     # so a paragraph always follows.
                     if (length(block$note)) paste(vapply(block$note, docx_paragraph, character(1), style_id = "TableNote", size = max(style$table_size - 1, 8)), collapse = "")
                     else docx_paragraph(run(""), "TableNote")),
      figure = {
        wide <- as.integer(round(914400 * block$width)); tall <- as.integer(round(914400 * block$height))
        image <- paste0("<w:p><w:pPr><w:pStyle w:val=\"TableText\"/>", if (!block$caption$above) "<w:keepNext/>", "<w:jc w:val=\"center\"/></w:pPr><w:r><w:drawing>",
          sprintf("<wp:inline distT=\"0\" distB=\"0\" distL=\"0\" distR=\"0\"><wp:extent cx=\"%d\" cy=\"%d\"/><wp:docPr id=\"%d\" name=\"Figure %d\" descr=\"%s\"/>", wide, tall, block$number, block$number, xml_text(block$alt)),
          sprintf("<a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic><pic:nvPicPr><pic:cNvPr id=\"%d\" name=\"figure%d.png\"/><pic:cNvPicPr/></pic:nvPicPr>", block$number, block$number),
          sprintf("<pic:blipFill><a:blip r:embed=\"rIdFigure%d\"/>", block$number), "<a:stretch><a:fillRect/></a:stretch></pic:blipFill>",
          sprintf("<pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"%d\" cy=\"%d\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr>", wide, tall),
          "</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
        if (block$caption$above) paste0(caption(block, "Caption"), image) else paste0(image, caption(block, "FigureCaption"))
      })
  }, character(1))
  namespaces <- paste0("xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" ",
    "xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\" xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" ",
    "xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"")
  declaration <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
  put(c(declaration, "<w:document ", namespaces, "><w:body>", body,
        "<w:sectPr><w:headerReference w:type=\"default\" r:id=\"rIdHeader\"/><w:pgSz w:w=\"12240\" w:h=\"15840\"/>",
        "<w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"720\" w:footer=\"720\" w:gutter=\"0\"/></w:sectPr></w:body></w:document>"), "word", "document.xml")
  put(docx_styles(style), "word", "styles.xml")
  author <- if (style$id == "mla" && nzchar(document$author)) runs_docx(run(paste0(document$author, " "))) else ""
  put(c(declaration, "<w:hdr ", namespaces, "><w:p><w:pPr><w:pStyle w:val=\"TableText\"/><w:jc w:val=\"right\"/></w:pPr>", author,
        "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> PAGE </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
        "<w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p></w:hdr>"), "word", "header1.xml")
  relation <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
  put(c(declaration, "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
        sprintf("<Relationship Id=\"rIdStyles\" Type=\"%sstyles\" Target=\"styles.xml\"/>", relation),
        sprintf("<Relationship Id=\"rIdHeader\" Type=\"%sheader\" Target=\"header1.xml\"/>", relation),
        vapply(figures, function(f) sprintf("<Relationship Id=\"rIdFigure%d\" Type=\"%simage\" Target=\"media/figure%d.png\"/>", f$number, relation, f$number), character(1)), "</Relationships>"), "word", "_rels", "document.xml.rels")
  put(c(declaration, "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
        sprintf("<Relationship Id=\"rId1\" Type=\"%sofficeDocument\" Target=\"word/document.xml\"/>", relation),
        "<Relationship Id=\"rId2\" Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties\" Target=\"docProps/core.xml\"/></Relationships>"), "_rels", ".rels")
  put(c(declaration, "<cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:title>",
        xml_text(document$title), "</dc:title><dc:creator>", xml_text(document$author), "</dc:creator></cp:coreProperties>"), "docProps", "core.xml")
  type <- "application/vnd.openxmlformats-officedocument.wordprocessingml."
  put(c(declaration, "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>",
        "<Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/>",
        sprintf("<Override PartName=\"/word/document.xml\" ContentType=\"%sdocument.main+xml\"/>", type), sprintf("<Override PartName=\"/word/styles.xml\" ContentType=\"%sstyles+xml\"/>", type),
        sprintf("<Override PartName=\"/word/header1.xml\" ContentType=\"%sheader+xml\"/>", type),
        "<Override PartName=\"/docProps/core.xml\" ContentType=\"application/vnd.openxmlformats-package.core-properties+xml\"/></Types>"), "[Content_Types].xml")
  setwd(folder)
  if (file.exists(target)) unlink(target)
  zip_files(target, c("[Content_Types].xml", setdiff(list.files(".", recursive = TRUE, all.files = TRUE), "[Content_Types].xml")))
  invisible(path)
}

# Older installations may lack the zip package, and most systems have a zip
# program that does the same work.
zip_files <- function(target, files) {
  if (requireNamespace("zip", quietly = TRUE)) zip::zip(target, files, mode = "mirror") else utils::zip(target, files, flags = "-r9Xq")
  if (!file.exists(target)) stop("The file could not be compressed. Install the zip package and try again.")
  invisible(target)
}

# Pages and pictures set with grid -----------------------------------------
#
# The same small typesetter makes PDF pages and table images. It measures each
# word on the open device, breaks lines, and places the pieces.

ms_face <- function(r) if (isTRUE(r$b) && isTRUE(r$i)) "bold.italic" else if (isTRUE(r$b)) "bold" else if (isTRUE(r$i)) "italic" else "plain"

# Width in inches on whichever device is open.
ms_width <- function(text, size, face) {
  grob <- grid::textGrob(text, gp = grid::gpar(fontsize = size, fontfamily = "serif", fontface = face))
  grid::convertWidth(grid::grobWidth(grob), "in", valueOnly = TRUE)
}

# Splits runs into words. Pieces with no space between them, such as an
# italic F and the bracket after it, stay in one word and never part.
ms_words <- function(x, size) {
  words <- list(); current <- list()
  close_word <- function() {
    if (length(current)) words[[length(words) + 1L]] <<- current
    current <<- list()
  }
  for (r in x) {
    parts <- strsplit(paste0(r$t, "\u0001"), " ", fixed = TRUE)[[1]]
    parts <- sub("\u0001$", "", parts)
    for (n in seq_along(parts)) {
      if (n > 1L) close_word()
      if (!nzchar(parts[n])) next
      font <- if (nzchar(r$v)) size * 0.7 else size
      current[[length(current) + 1L]] <- list(t = parts[n], face = ms_face(r), size = font, v = r$v, w = ms_width(parts[n], font, ms_face(r)))
    }
  }
  close_word()
  words
}

ms_lines <- function(x, width, size, first = 0, hanging = 0) {
  words <- ms_words(x, size)
  # The width of a lone space is reported as zero by some devices, so it is
  # taken from the difference between two strings.
  space <- ms_width("n n", size, "plain") - ms_width("nn", size, "plain")
  lines <- list(); current <- list(); used <- 0; left <- first
  for (word in words) {
    w <- sum(vapply(word, `[[`, numeric(1), "w"))
    if (length(current) && left + used + space + w > width) {
      lines[[length(lines) + 1L]] <- list(words = current, used = used, left = left)
      current <- list(); used <- 0; left <- hanging
    }
    # A single string wider than the line, usually a web address, is cut by
    # characters so it cannot run off the page.
    while (left + w > width && length(word) == 1L && nchar(word[[1]]$t) > 4L) {
      piece <- word[[1]]
      take <- max(1L, floor(nchar(piece$t) * (width - left) / w) - 1L)
      head <- piece; head$t <- substr(piece$t, 1L, take); head$w <- ms_width(head$t, piece$size, piece$face)
      lines[[length(lines) + 1L]] <- list(words = list(list(head)), used = head$w, left = left)
      piece$t <- substr(piece$t, take + 1L, nchar(piece$t)); piece$w <- ms_width(piece$t, piece$size, piece$face)
      word <- list(piece); w <- piece$w; left <- hanging
    }
    used <- used + if (length(current)) space + w else w
    current[[length(current) + 1L]] <- word
  }
  if (length(current)) lines[[length(lines) + 1L]] <- list(words = current, used = used, left = left)
  attr(lines, "space") <- space
  lines
}

# `y` is the baseline measured down from the top of the current page or image.
ms_draw_line <- function(line, x, y, width, side, size, space, height) {
  at <- switch(side, center = x + (width - line$used) / 2, right = x + width - line$used, x + line$left)
  for (word in line$words) {
    for (piece in word) {
      shift <- switch(piece$v, sup = size * 0.33, sub = -size * 0.14, 0) / 72
      grid::grid.text(piece$t, x = grid::unit(at, "in"), y = grid::unit(height - y + shift, "in"), just = c("left", "bottom"), vjust = 0,
                      gp = grid::gpar(fontsize = piece$size, fontfamily = "serif", fontface = piece$face, col = "black"))
      at <- at + piece$w
    }
    at <- at + space
  }
}

# Each piece knows its height and how to place itself at a given depth, so a
# page and a cropped picture can share all of them.
ms_piece_text <- function(x, width, size, side = "left", leading = 1.2, first = 0, hanging = 0, after = 0, keep = FALSE) {
  lines <- ms_lines(x, width, size, first, hanging)
  step <- size * leading / 72
  lapply(seq_along(lines), function(n) {
    list(height = step + if (n == length(lines)) after else 0, keep = keep,
         draw = function(x0, y0, page) ms_draw_line(lines[[n]], x0, y0 + step * 0.5 + size * 0.36 / 72, width, side, size, attr(lines, "space"), page))
  })
}

# IEEE closes its tables with a double line.
ms_rule <- function(x0, x1, y, page, double = FALSE) {
  for (shift in if (double) c(0, 0.025) else 0) {
    grid::grid.lines(x = grid::unit(c(x0, x1), "in"), y = grid::unit(rep(page - y - shift, 2), "in"), gp = grid::gpar(lwd = 0.8, col = "black"))
  }
}

# Finds the largest type size at which every column fits across the page.
ms_table_layout <- function(block, style, width) {
  columns <- seq_along(block$headers)
  headers <- if (style$head_bold) lapply(block$headers, restyle_runs, b = TRUE) else block$headers
  natural <- function(size) {
    gap <- size / 72
    one_line <- function(x) max(0, vapply(ms_lines(x, 1e4, size), `[[`, numeric(1), "used"))
    body <- vapply(columns, function(n) max(vapply(unique(block$cells[[n]]), one_line, numeric(1))), numeric(1))
    word <- vapply(headers, function(h) max(0, vapply(ms_words(h, size), function(w) sum(vapply(w, `[[`, numeric(1), "w")), numeric(1))), numeric(1))
    # A long label column may wrap, so it does not force the numbers to shrink.
    pmax(pmin(body, 2.6), word) + gap
  }
  size <- style$table_size
  widths <- natural(size)
  while (sum(widths) > width && size > 5.5) {
    size <- size - 0.5
    widths <- natural(size)
  }
  if (sum(widths) > width) widths <- widths * width / sum(widths)
  # Spare room goes to every column alike, up to a readable gap.
  spare <- min((width - sum(widths)) / length(widths), 0.35)
  list(size = size, widths = widths + max(spare, 0), headers = headers)
}

ms_pieces_table <- function(block, style, width) {
  layout <- ms_table_layout(block, style, width)
  size <- layout$size; widths <- layout$widths; total <- sum(widths)
  indent <- if (style$id == "ieee") (width - total) / 2 else 0
  starts <- indent + c(0, utils::head(cumsum(widths), -1))
  gap <- size / 72
  align_of <- function(n) if (n == 1L || !block$numeric[n]) "left" else style$body_align
  step <- size * 1.22 / 72; pad <- size * 0.28 / 72
  # A table of ordinary length stays on one page with its note. A long one has
  # to be allowed to break.
  whole <- block$rows <= 20L
  make_row <- function(contents, top = FALSE, bottom = "", head = FALSE) {
    lines <- lapply(seq_along(contents), function(n) ms_lines(contents[[n]], widths[n] - gap * 0.6, size))
    deep <- max(1L, lengths(lines))
    list(height = deep * step + 2 * pad, keep = head || whole,
         draw = function(x0, y0, page) {
           if (top) ms_rule(x0 + indent, x0 + indent + total, y0, page, style$double_rule)
           for (n in seq_along(lines)) {
             lower <- if (head) deep - length(lines[[n]]) else 0L
             for (k in seq_along(lines[[n]])) {
               ms_draw_line(lines[[n]][[k]], x0 + starts[n] + gap * 0.3, y0 + pad + (lower + k - 0.5) * step + size * 0.36 / 72,
                            widths[n] - gap * 0.6, align_of(n), size, attr(lines[[n]], "space"), page)
             }
           }
           if (nzchar(bottom)) ms_rule(x0 + indent, x0 + indent + total, y0 + deep * step + 2 * pad, page, bottom == "outer" && style$double_rule)
         })
  }
  head <- make_row(layout$headers, top = TRUE, bottom = "inner", head = TRUE)
  rows <- lapply(seq_len(block$rows), function(r) make_row(lapply(block$cells, `[[`, r), bottom = if (r == block$rows) "outer" else ""))
  c(list(head), rows)
}

ms_pieces_block <- function(block, style, width, leading) {
  gap <- list(list(height = 0.22, keep = FALSE, draw = function(x0, y0, page) NULL))
  small <- if (style$id == "ieee") 8 else style$size
  caption <- function(keep) unlist(lapply(block$caption$lines, function(l) ms_piece_text(l, width, small, block$caption$side, 1.35, after = 0.04, keep = keep)), recursive = FALSE)
  switch(block$type,
    subheading = c(if (leading > 1.4) list() else gap, ms_piece_text(block$runs, width, style$size, "left", leading, keep = TRUE)),
    heading = ms_piece_text(block$runs, width, style$size, block$side %||% style$heading_align, leading, keep = TRUE),
    paragraph = ms_piece_text(block$runs, width, style$size, "left", leading, first = style$indent),
    reference = ms_piece_text(block$runs, width, style$size, "left", leading, hanging = 0.5),
    table = c(if (leading > 1.4) gap, caption(TRUE), ms_pieces_table(block, style, width),
              list(list(height = 0.07, keep = length(block$note) > 0L, draw = function(x0, y0, page) NULL)),
              unlist(lapply(block$note, ms_piece_text, width = width, size = max(style$table_size - 1, 8), leading = 1.25), recursive = FALSE), gap),
    figure = {
      image <- list(list(height = block$height, keep = !block$caption$above, draw = function(x0, y0, page) {
        print(block$plot, vp = grid::viewport(x = grid::unit(x0 + width / 2, "in"), y = grid::unit(page - y0 - block$height / 2, "in"),
                                              width = grid::unit(width, "in"), height = grid::unit(block$height, "in")), newpage = FALSE)
      }))
      c(if (block$caption$above) c(caption(TRUE), image) else c(image, caption(FALSE)), gap)
    })
}

# capabilities("cairo") says how R was built. On a Mac without XQuartz it still
# says yes, and then the device fails to load with only a warning and no file
# appears. Opening one is the only reliable way to know, and once is enough.
cairo_state <- new.env(parent = emptyenv())
cairo_works <- function() {
  if (is.null(cairo_state$works)) {
    scratch <- tempfile(fileext = ".pdf")
    previous <- grDevices::dev.cur()
    cairo_state$works <- isTRUE(unname(capabilities("cairo"))) && tryCatch(suppressWarnings({
      grDevices::cairo_pdf(scratch, width = 1, height = 1)
      opened <- !identical(grDevices::dev.cur(), previous)
      if (opened) grDevices::dev.off()
      opened
    }), error = function(e) FALSE)
    if (previous > 1L && previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
    unlink(scratch)
  }
  cairo_state$works
}

# A vector device that can set Greek letters and a true minus sign. The plain
# pdf() device cannot, and Cairo is missing from a Mac without XQuartz, where
# the system's own Quartz device does the job.
open_vector_device <- function(path, format, width, height) {
  if (format == "svg") {
    if (requireNamespace("svglite", quietly = TRUE)) return(svglite::svglite(path, width = width, height = height, bg = "white"))
    return(grDevices::svg(path, width = width, height = height, bg = "white"))
  }
  cairo <- cairo_works()
  if (format == "eps") {
    if (cairo) return(grDevices::cairo_ps(path, width = width, height = height, onefile = FALSE, bg = "white"))
    stop("EPS export needs Cairo graphics, which come with XQuartz on a Mac. SVG and PDF work without it.")
  }
  if (cairo) return(grDevices::cairo_pdf(path, width = width, height = height, onefile = TRUE, bg = "white"))
  if (identical(unname(Sys.info()[["sysname"]]), "Darwin")) {
    return(grDevices::quartz(type = "pdf", file = path, width = width, height = height, bg = "white"))
  }
  stop("PDF export needs an R build with Cairo graphics. Word and HTML work without it.")
}

# ragg gives cleaner text than the built-in bitmap devices and works on a Mac
# without XQuartz, so it is tried first.
open_image_device <- function(path, format, width, height, dpi) {
  if (format %in% c("svg", "eps", "pdf")) return(open_vector_device(path, format, width, height))
  if (requireNamespace("ragg", quietly = TRUE)) {
    return(switch(format,
      png = ragg::agg_png(path, width, height, units = "in", res = dpi, background = "white"),
      tiff = ragg::agg_tiff(path, width, height, units = "in", res = dpi, background = "white", compression = "lzw"),
      jpg = ragg::agg_jpeg(path, width, height, units = "in", res = dpi, background = "white", quality = 95)))
  }
  switch(format,
    png = grDevices::png(path, width, height, units = "in", res = dpi, bg = "white"),
    tiff = grDevices::tiff(path, width, height, units = "in", res = dpi, bg = "white", compression = "lzw"),
    jpg = grDevices::jpeg(path, width, height, units = "in", res = dpi, bg = "white", quality = 95))
}

# Runs code with a device open and always closes that same device, so an error
# halfway through a page cannot leave the app writing its next figure into a
# half-finished file.
with_device <- function(open, code) {
  previous <- grDevices::dev.cur()
  open()
  device <- grDevices::dev.cur()
  # Some devices fail with a warning and leave the old one current. Carrying on
  # would spoil a figure that belongs to someone else.
  if (identical(device, previous)) stop("This computer could not start the graphics needed for that file type. Word and HTML work without them.")
  on.exit({
    if (device %in% grDevices::dev.list()) grDevices::dev.off(device)
    if (previous > 1L && previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
  }, add = TRUE)
  force(code)
}

write_manuscript_pdf <- function(document, path) {
  style <- document$style
  page_width <- 8.5; page_height <- 11; margin <- 1
  width <- page_width - 2 * margin; bottom <- page_height - margin
  leading <- if (style$spacing >= 2) 2 * 1.15 else 1.25
  with_device(function() open_vector_device(path, "pdf", page_width, page_height), {
    page <- 0L; y <- bottom + 1
    new_page <- function() {
      grid::grid.newpage()
      page <<- page + 1L
      label <- if (style$id == "mla" && nzchar(document$author)) paste(document$author, page) else as.character(page)
      header <- ms_lines(run(label), width, style$size)
      ms_draw_line(header[[1]], margin, 0.62, width, "right", style$size, attr(header, "space"), page_height)
      y <<- margin
    }
    new_page()
    pieces <- unlist(lapply(document$blocks, function(b) ms_pieces_block(b, style, width, leading)), recursive = FALSE)
    n <- 1L
    while (n <= length(pieces)) {
      # Pieces marked keep travel with whatever follows them, so a title never
      # sits alone at the foot of a page.
      last <- n
      while (last < length(pieces) && isTRUE(pieces[[last]]$keep)) last <- last + 1L
      needed <- sum(vapply(pieces[n:last], `[[`, numeric(1), "height"))
      if (y + needed > bottom && y > margin) new_page()
      for (k in n:last) {
        pieces[[k]]$draw(margin, y, page_height)
        y <- y + pieces[[k]]$height
      }
      n <- last + 1L
    }
  })
  invisible(path)
}

# One table or figure as a picture, cropped to its own height.
write_manuscript_image <- function(block, style, path, format, dpi = 300, width = 6.5) {
  edge <- 0.12
  measure <- function() ms_pieces_block(block, style, width, 1.35)
  # The first pass only measures. It runs on a scratch file of the same kind,
  # because word widths differ slightly between devices.
  scratch <- tempfile(fileext = paste0(".", format))
  on.exit(unlink(scratch), add = TRUE)
  height <- with_device(function() open_image_device(scratch, format, width + 2 * edge, 4, 72), {
    grid::grid.newpage()
    pieces <- measure()
    sum(vapply(pieces, `[[`, numeric(1), "height")) - 0.22 + 2 * edge
  })
  # A very long table would ask for a bitmap too large to hold in memory.
  if (height > 60) stop("This table is too long for one picture. Export it as Word, PDF, or HTML instead.")
  with_device(function() open_image_device(path, format, width + 2 * edge, height, dpi), {
    grid::grid.newpage()
    y <- edge
    for (piece in measure()) {
      piece$draw(edge, y, height)
      y <- y + piece$height
    }
  })
  invisible(path)
}

# One entry point for the page and the tests -------------------------------

# The parts that can stand alone as a picture.
manuscript_items <- function(document) Filter(function(b) b$type %in% c("table", "figure"), document$blocks)

# A picture holds one table or one figure, and LaTeX keeps its figure in a
# second file, so either of those can turn the download into a ZIP. The name
# has to be known before anything is written, which is why this is separate.
manuscript_extension <- function(document, format) {
  if (format %in% MANUSCRIPT_IMAGES) return(if (length(manuscript_items(document)) == 1L) format else "zip")
  if (format == "tex" && length(manuscript_figures(document))) return("zip")
  format
}

write_manuscript <- function(document, path, format = "docx", dpi = 300) {
  format <- tolower(format)
  if (!format %in% c(MANUSCRIPT_DOCUMENTS, MANUSCRIPT_IMAGES)) stop("Choose Word, PDF, HTML, LaTeX, PNG, TIFF, JPEG, SVG, or EPS.")
  if (!length(document$blocks)) stop("This result has nothing of that kind to export. Choose the whole results section instead.")
  if (format == "docx") return(write_manuscript_docx(document, path))
  if (format == "pdf") return(write_manuscript_pdf(document, path))
  if (format == "html") return(write_manuscript_html(document, path))
  dpi <- if (length(dpi) == 1L && dpi %in% c(300, 600)) dpi else 300
  items <- manuscript_items(document)
  if (format != "tex" && !length(items)) stop("Text is exported as a document. Choose Word, PDF, HTML, or LaTeX for the results text.")
  if (format != "tex" && length(items) == 1L) return(write_manuscript_image(items[[1]], document$style, path, format, dpi))
  if (format == "tex" && !length(manuscript_figures(document))) {
    writeLines(enc2utf8(manuscript_latex(document)), path, useBytes = TRUE)
    return(invisible(path))
  }
  folder <- tempfile("daybreak-manuscript-")
  dir.create(folder)
  target <- file.path(normalizePath(dirname(path), mustWork = TRUE), basename(path))
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  if (format == "tex") {
    writeLines(enc2utf8(manuscript_latex(document)), file.path(folder, "results.tex"), useBytes = TRUE)
    for (figure in manuscript_figures(document)) {
      with_device(function() open_vector_device(file.path(folder, sprintf("figure-%d.pdf", figure$number)), "pdf", figure$width, figure$height), print(figure$plot))
    }
  } else {
    for (item in items) {
      write_manuscript_image(item, document$style, file.path(folder, sprintf("%s-%d.%s", item$type, item$number, format)), format, dpi)
    }
  }
  setwd(folder)
  if (file.exists(target)) unlink(target)
  zip_files(target, list.files("."))
  invisible(path)
}
