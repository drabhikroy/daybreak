# Export for a paper ----------------------------------------------------------
#
# A formatted table is copied into print without a second look, so these checks
# compare the printed characters with values worked out here by other means, and
# run every method through every style.

tooth_result <- function() run_analysis("independent_t", load_sample("tooth"), list(outcome = "len", group = "supp"), list())
iris_result <- function() run_analysis("one_way_anova", load_sample("iris"), list(outcome = "Sepal.Length", group = "Species"), list())

document_text <- function(document) {
  paste(unlist(lapply(document$blocks, function(block) c(
    if (length(block$caption)) vapply(block$caption$lines, runs_plain, character(1)),
    if (length(block$runs)) runs_plain(block$runs),
    if (length(block$headers)) vapply(block$headers, runs_plain, character(1)),
    if (length(block$cells)) unlist(lapply(block$cells, function(column) vapply(column, runs_plain, character(1)))),
    vapply(block$note %||% list(), runs_plain, character(1))
  ))), collapse = "\n")
}

plain_spaces <- function(x) gsub("\u00a0", " ", x, fixed = TRUE)

testthat::test_that("printed t test values match a direct calculation", {
  tooth <- load_sample("tooth")
  direct <- stats::t.test(len ~ supp, data = tooth)
  text <- plain_spaces(document_text(build_manuscript(tooth_result(), "apa")))
  testthat::expect_match(text, sprintf("t(%.2f) = %.2f, p = %s", direct$parameter, direct$statistic, sub("^0", "", sprintf("%.3f", direct$p.value))), fixed = TRUE)
  testthat::expect_match(text, sprintf("95%% CI [\u2212%.2f, %.2f]", abs(direct$conf.int[1]), direct$conf.int[2]), fixed = TRUE)
  for (group in c("OJ", "VC")) {
    values <- tooth$len[tooth$supp == group]
    testthat::expect_match(text, sprintf("%s (M = %.2f, SD = %.2f, n = %d)", group, mean(values), stats::sd(values), length(values)), fixed = TRUE)
  }
})

testthat::test_that("each manual writes a small p-value its own way", {
  written <- function(id, p) plain_spaces(runs_plain(ms_p_text(p, manuscript_style(id))))
  testthat::expect_identical(written("apa", 0.0000001), "p < .001")
  testthat::expect_identical(written("apa", 0.0312), "p = .031")
  testthat::expect_identical(written("ama", 0.0312), "P = .03")
  testthat::expect_identical(written("ama", 0.0471), "P = .047")
  testthat::expect_identical(written("ama", 0.0042), "P = .004")
  testthat::expect_identical(written("ama", 0.998), "P > .99")
  testthat::expect_identical(written("ieee", 0.0312), "p = 0.031")
  testthat::expect_identical(written("ieee", 0), "p < 0.001")
})

testthat::test_that("numbers keep their size, sign, and meaning", {
  apa <- manuscript_style("apa"); ieee <- manuscript_style("ieee")
  shown <- function(x, style = apa, ...) runs_plain(ms_number(x, style, ...))
  testthat::expect_identical(shown(-0.5), "\u22120.50")
  testthat::expect_identical(shown(-0.5, bounded = TRUE), "\u2212.50")
  testthat::expect_identical(shown(-0.5, ieee, bounded = TRUE), "\u22120.50")
  testthat::expect_identical(shown(0.00321), "0.0032")
  testthat::expect_identical(shown(12345.678), "12,345.68")
  testthat::expect_identical(shown(12345.678, ieee), "12345.68")
  testthat::expect_identical(shown(3.523e17), "3.52 \u00d7 1017")
  testthat::expect_identical(ms_number(3.523e17, apa)[[3]]$v, "sup")
  testthat::expect_identical(shown(9.999e6), "1.00 \u00d7 107")
  testthat::expect_identical(shown(NA), "")
})

testthat::test_that("captions sit where each manual puts them", {
  apa <- ms_caption("table", 2, "Means by group", manuscript_style("apa"))
  testthat::expect_identical(vapply(apa$lines, runs_plain, character(1)), c("Table 2", "Means by Group"))
  testthat::expect_true(apa$lines[[1]][[1]]$b && apa$lines[[2]][[1]]$i)
  testthat::expect_true(ms_caption("figure", 1, "Means", manuscript_style("apa"))$above)
  mla <- ms_caption("figure", 3, "Means by group", manuscript_style("mla"))
  testthat::expect_false(mla$above)
  testthat::expect_identical(runs_plain(mla$lines[[1]]), "Fig. 3. Means by Group.")
  ieee <- ms_caption("table", 4, "Means by group", manuscript_style("ieee"))
  testthat::expect_identical(vapply(ieee$lines, runs_plain, character(1)), c("TABLE IV", "MEANS BY GROUP"))
  testthat::expect_identical(runs_plain(ms_caption("table", 1, "Means by group", manuscript_style("chicago"))$lines[[1]]), "Table 1. Means by group")
  testthat::expect_identical(runs_plain(ms_caption("table", 1, "Means by group", manuscript_style("ama"))$lines[[1]]), "Table 1. Means by Group")
})

testthat::test_that("a column name is never recapitalized in a title", {
  title <- ms_title("Pairwise comparisons for sepal length by plot_id", manuscript_style("apa"), keep = c("sepal length", "plot_id"))
  testthat::expect_identical(title, "Pairwise Comparisons for sepal length by plot_id")
  testthat::expect_identical(ms_title("One-sample t test", manuscript_style("apa")), "One-Sample t Test")
})

testthat::test_that("factor terms are split at the longest matching predictor", {
  testthat::expect_identical(ms_term("agegroupold", c("age", "agegroup")), "agegroup: old")
  testthat::expect_identical(ms_term("age", c("age", "agegroup")), "age")
  testthat::expect_identical(ms_term("(Intercept)", "age"), "Intercept")
  testthat::expect_identical(ms_term("wt:hp", c("wt", "hp")), "wt \u00d7 hp")
})

testthat::test_that("repeated measures report cases and not rows", {
  testthat::skip_if_not_installed("nlme")
  data <- load_sample("orthodont")
  result <- run_analysis("friedman", data, list(outcome = "distance", within = "age", id = "Subject"), list())
  text <- plain_spaces(document_text(build_manuscript(result, "apa")))
  testthat::expect_match(text, "N = 27)", fixed = TRUE)
  testthat::expect_match(text, "108 rows from 27 cases.", fixed = TRUE)
  testthat::expect_false(grepl("N = 108", text, fixed = TRUE))
})

testthat::test_that("numbering starts where it is told and a cleared box starts at one", {
  numbers <- function(...) vapply(manuscript_items(build_manuscript(iris_result(), "apa", ...)), function(b) as.numeric(b$number), numeric(1))
  testthat::expect_identical(numbers(first_table = 4, first_figure = 2), c(4, 5, 6, 2))
  testthat::expect_identical(numbers(first_table = NA, first_figure = -3), c(1, 2, 3, 1))
})

testthat::test_that("the page and the export show the pairwise rows the prose mentions", {
  result <- iris_result()
  html <- as.character(result_tabs_ui(result, build_narrative(result), build_accessible_explanation(result)))
  testthat::expect_match(html, "Pairwise comparisons", fixed = TRUE)
  testthat::expect_match(html, "versicolor-setosa", fixed = TRUE)
  testthat::expect_match(document_text(build_manuscript(result)), "versicolor-setosa", fixed = TRUE)
})

testthat::test_that("every method builds in every style with matching columns", {
  samples <- names(available_samples())
  data_sets <- lapply(stats::setNames(samples, samples), load_sample)
  built <- 0L
  for (id in names(ANALYSES)) {
    spec <- ANALYSES[[id]]; spec$id <- id
    testthat::expect_true(id %in% names(METHOD_PHRASES), info = id)
    for (sample in samples) {
      data <- data_sets[[sample]]
      if (!isTRUE(method_feasibility(spec, data)$possible)) next
      roles <- default_role_values(spec, data, sample, id)
      for (role in spec$roles) {
        if (is.null(roles[[role$id]]) || identical(roles[[role$id]], "")) roles[[role$id]] <- if (grepl("many|predictors", role$type)) character(0) else ""
      }
      result <- tryCatch(suppressWarnings(run_analysis(id, data, roles, list())), error = function(e) NULL)
      if (is.null(result)) next
      for (style in names(MANUSCRIPT_STYLES)) {
        document <- build_manuscript(result, style)
        for (table in Filter(function(b) b$type == "table", document$blocks)) {
          testthat::expect_true(all(lengths(table$cells) == table$rows), info = paste(id, style))
          testthat::expect_identical(length(table$cells), length(table$headers), info = paste(id, style))
        }
        text <- document_text(document)
        testthat::expect_false(grepl("\\b(NA|NaN|NULL|Inf)\\b", text), info = paste(id, style))
        testthat::expect_true(nzchar(manuscript_html_body(document)))
        testthat::expect_true(length(manuscript_latex(document)) > 10L)
      }
      built <- built + 1L
      break
    }
  }
  testthat::expect_gte(built, 45L)
})

testthat::test_that("every file type is written with the right signature", {
  document <- build_manuscript(tooth_result(), "mla", author = "Roy")
  signature <- function(path) readBin(path, "raw", 4L)
  zip_mark <- as.raw(c(0x50, 0x4b, 0x03, 0x04))
  write <- function(format, from = document) {
    path <- tempfile(fileext = paste0(".", manuscript_extension(from, format)))
    write_manuscript(from, path, format)
    testthat::expect_gt(file.size(path), 500)
    path
  }
  before <- length(grDevices::dev.list())
  testthat::expect_identical(signature(write("docx")), zip_mark)
  testthat::expect_identical(rawToChar(signature(write("pdf"))), "%PDF")
  testthat::expect_match(readLines(write("html"), n = 1L), "<!DOCTYPE html>", fixed = TRUE)
  tex <- write("tex")
  testthat::expect_setequal(utils::unzip(tex, list = TRUE)$Name, c("results.tex", "figure-1.pdf"))
  pictures <- write("png")
  testthat::expect_setequal(utils::unzip(pictures, list = TRUE)$Name, c("table-1.png", "table-2.png", "figure-1.png"))
  one <- build_manuscript(tooth_result(), "apa", "figure")
  testthat::expect_identical(signature(write("png", one))[2:4], charToRaw("PNG"))
  testthat::expect_identical(signature(write("jpg", one))[1:2], as.raw(c(0xff, 0xd8)))
  testthat::expect_true(rawToChar(signature(write("tiff", one))[1:2]) %in% c("II", "MM"))
  testthat::expect_match(paste(readLines(write("svg", one), warn = FALSE), collapse = " "), "<svg", fixed = TRUE)
  if (cairo_works()) testthat::expect_identical(rawToChar(signature(write("eps", one))), "%!PS")
  # A device left open would swallow the next figure the app tries to show.
  testthat::expect_identical(length(grDevices::dev.list()), before)
})

# R can report Cairo as present when its library cannot load, which is the usual
# state of a Mac without XQuartz.
testthat::test_that("graphics that cannot start give a message and spare open figures", {
  grDevices::pdf(NULL)
  mine <- grDevices::dev.cur()
  testthat::expect_error(with_device(function() NULL, grid::grid.newpage()), "could not start the graphics", fixed = TRUE)
  testthat::expect_identical(grDevices::dev.cur(), mine)
  known <- cairo_state$works
  cairo_state$works <- NULL
  cairo_works()
  testthat::expect_identical(grDevices::dev.cur(), mine)
  cairo_state$works <- FALSE
  one <- build_manuscript(tooth_result(), "apa", "figure")
  testthat::expect_error(write_manuscript(one, tempfile(fileext = ".eps"), "eps"), "XQuartz", fixed = TRUE)
  cairo_state$works <- known
  grDevices::dev.off(mine)
})

testthat::test_that("the Word file holds readable parts and escapes hostile names", {
  hostile <- "x</w:t><script>alert(1)</script>&\"\u0002"
  data <- data.frame(stats::rnorm(30), rep(c("a<b", "c&d"), 15))
  names(data) <- c(hostile, "grp")
  document <- build_manuscript(run_analysis("independent_t", data, list(outcome = hostile, group = "grp"), list()), "apa")
  path <- tempfile(fileext = ".docx")
  write_manuscript(document, path, "docx")
  folder <- tempfile("unpacked-")
  utils::unzip(path, exdir = folder)
  xml <- paste(readLines(file.path(folder, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  testthat::expect_false(grepl("<script", xml, fixed = TRUE))
  testthat::expect_match(xml, "&lt;script&gt;", fixed = TRUE)
  testthat::expect_false(grepl("\u0002", xml, fixed = TRUE))
  if (requireNamespace("xml2", quietly = TRUE)) {
    for (part in list.files(folder, pattern = "[.](xml|rels)$", recursive = TRUE, all.files = TRUE, full.names = TRUE)) testthat::expect_silent(xml2::read_xml(part))
  }
  testthat::expect_false(grepl("<script", manuscript_html_body(document), fixed = TRUE))
  latex <- paste(manuscript_latex(build_manuscript(run_analysis("one_sample_t", stats::setNames(data[1], "a_b\\input{x}"), list(outcome = "a_b\\input{x}"), list()))), collapse = "\n")
  testthat::expect_false(grepl("\\input{", latex, fixed = TRUE))
})

testthat::test_that("results text refuses a picture format in plain words", {
  document <- build_manuscript(tooth_result(), "apa", "text")
  testthat::expect_error(write_manuscript(document, tempfile(), "png"), "Text is exported as a document", fixed = TRUE)
  testthat::expect_error(write_manuscript(document, tempfile(), "xyz"), "Choose Word", fixed = TRUE)
})

testthat::test_that("the panel labels its controls and offers every style", {
  html <- as.character(export_panel_ui(list(style = "mla", contents = "text")))
  for (style in MANUSCRIPT_STYLES) testthat::expect_match(html, style$label, fixed = TRUE)
  testthat::expect_match(html, "<option value=\"mla\" selected>", fixed = TRUE)
  testthat::expect_false(grepl("value=\"tiff\"", sub(".*id=\"ms_format\"(.*?)</select>.*", "\\1", html), fixed = TRUE))
  for (id in c("ms_style", "ms_contents", "ms_format")) testthat::expect_match(html, sprintf("for=\"%s\"", id), fixed = TRUE)
})

testthat::test_that("a grid of counts names both variables and matches the data", {
  diagnoses <- load_sample("diagnoses")
  roles <- list(rater_1 = "new_orleans_neurologist", rater_2 = "winnipeg_neurologist")
  document <- build_manuscript(run_analysis("agreement", diagnoses, roles, list()), "apa", "tables")
  grid <- document$blocks[[1]]
  testthat::expect_identical(runs_plain(grid$headers[[1]]), "new_orleans_neurologist")
  testthat::expect_match(runs_plain(grid$note[[1]]), "Columns show winnipeg_neurologist.", fixed = TRUE)
  direct <- table(diagnoses[[roles$rater_1]], diagnoses[[roles$rater_2]])
  first_row <- runs_plain(grid$cells[[1]][[1]]); first_column <- runs_plain(grid$headers[[2]])
  testthat::expect_identical(runs_plain(grid$cells[[2]][[1]]), as.character(direct[first_row, first_column]))
})
