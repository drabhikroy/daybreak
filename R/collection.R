# The collection -------------------------------------------------------------
#
# A paper rarely rests on one analysis. Results saved here are kept as they were
# on the day they ran, with their own labels, filters, and settings, and leave as
# one document whose tables and figures are numbered straight through.

COLLECTION_LIMIT <- 40L
COMPARISON_LIMIT <- 5L

# Only models that report the same kind of number can share a table. A slope
# beside an odds ratio would invite a comparison that means nothing.
COMPARABLE_MODELS <- c("linear_regression", "logistic_regression", "poisson_regression", "negative_binomial", "ordinal_regression", "cox_regression",
                       "hlm_linear", "hlm_logistic", "survey_linear", "survey_logistic", "pooled_linear", "pooled_logistic")

collection_title <- function(result) {
  subject <- ms_subject(result)
  by <- result$extras$group %||% result$extras$within
  if (result$method == "table_one") return(if (nzchar(result$extras$group)) paste("Characteristics by", result$extras$group) else "Characteristics of the sample")
  name <- method_name(result$method)
  if (!is.null(subject)) name <- paste0(name, ": ", subject)
  if (length(by) == 1L && nzchar(by)) name <- paste(name, "by", by)
  predictors <- result$extras$predictors
  if (length(predictors)) name <- paste(name, "on", if (length(predictors) > 3L) sprintf("%d predictors", length(predictors)) else paste(predictors, collapse = ", "))
  name
}

collection_item <- function(result, id) {
  list(id = id, kind = "result", title = collection_title(result), result = session_safe_result(result))
}

comparison_item <- function(results, id) {
  comparison_check(results)
  results <- lapply(results, session_safe_result)
  outcomes <- unique(vapply(results, function(r) as.character(ms_subject(r) %||% ""), character(1)))
  title <- sprintf("%d models side by side", length(results))
  if (length(outcomes) == 1L && nzchar(outcomes)) title <- paste(title, "for", outcomes)
  list(id = id, kind = "comparison", title = title, results = results)
}

comparison_check <- function(results) {
  if (length(results) < 2L) stop("Choose at least two saved models to compare.")
  if (length(results) > COMPARISON_LIMIT) stop(sprintf("Choose up to %d models, so the table still fits on a page.", COMPARISON_LIMIT))
  methods <- unique(vapply(results, `[[`, character(1), "method"))
  if (length(methods) > 1L) stop("These models report different kinds of numbers. Compare models made with the same method.")
  if (!methods %in% COMPARABLE_MODELS) stop("Side-by-side tables work for regression models.")
  events <- unique(vapply(results, function(r) as.character(r$extras$event %||% ""), character(1)))
  outcomes <- unique(vapply(results, function(r) as.character(ms_subject(r) %||% ""), character(1)))
  if (length(events) > 1L && length(outcomes) == 1L) stop("These models predict different categories of the same outcome, so their numbers point in different directions.")
  invisible(TRUE)
}

# One row per term and one column per model. Each cell carries the estimate and
# its interval, because an estimate on its own cannot show whether two models
# really disagree.
comparison_table <- function(results, style, digits = 2) {
  comparison_check(results)
  method <- results[[1]]$method
  term_lists <- lapply(results, function(r) vapply(as.character(r$estimates$Term), ms_term, character(1), predictors = r$extras$predictors, USE.NAMES = FALSE))
  terms <- unique(unlist(term_lists))
  terms <- c(setdiff(terms, "Intercept"), intersect("Intercept", terms))
  cells <- list(lapply(terms, run))
  for (k in seq_along(results)) {
    e <- results[[k]]$estimates
    cells[[k + 1L]] <- lapply(terms, function(term) {
      row <- match(term, term_lists[[k]])
      if (is.na(row)) return(run(""))
      runs(ms_number(e$Estimate[row], style, digits), " ", ms_interval(e$Lower[row], e$Upper[row], style, digits))
    })
  }
  metrics <- unique(unlist(lapply(results, function(r) as.character(r$fit$Metric))))
  metrics <- setdiff(metrics, c("Rows used", "BIC", "Null deviance", "Log likelihood", "Likelihood-ratio p"))
  extra <- function(label, value) {
    cells[[1]] <<- c(cells[[1]], list(label))
    for (k in seq_along(results)) cells[[k + 1L]] <<- c(cells[[k + 1L]], list(value(results[[k]])))
  }
  extra(it("N"), function(r) ms_count(r$n_used, style))
  for (metric in metrics) extra(capital_runs(ms_fit_label(metric)), function(r) {
    at <- match(metric, r$fit$Metric)
    if (is.na(at)) run("") else ms_fit_value(metric, r$fit$Value[at], style, digits) %||% run("")
  })
  outcomes <- vapply(results, function(r) as.character(ms_subject(r) %||% ""), character(1))
  sizes <- vapply(results, function(r) as.numeric(r$n_used), numeric(1))
  symbol <- ms_estimate_symbol(method) %||% run("estimate")
  note <- runs("Cells show ", symbol, " with its ", sprintf("%s%% CI", interval_width(results[[1]])), ".",
               if (length(unique(outcomes)) > 1L) paste0(" ", paste(sprintf("Model %d predicts %s.", seq_along(outcomes), outcomes), collapse = " ")),
               # Different rows make a change in a coefficient hard to read, and
               # the usual cause, a predictor with blanks, is easy to miss.
               if (length(unique(sizes)) > 1L) " The models used different numbers of rows, so part of any change between them may come from the rows.")
  known <- c(CI = "confidence interval", OR = "odds ratio", RR = "rate ratio", HR = "hazard ratio")
  used <- c("CI", intersect(runs_plain(symbol), names(known)))
  title <- if (length(unique(outcomes)) == 1L && nzchar(outcomes[1])) paste("Models compared for", outcomes[1]) else "Models compared"
  list(type = "table", title = title, keep = unique(unlist(lapply(results, ms_data_names))), note = ms_note(note, known[used], style),
       headers = c(list(run("Term")), lapply(seq_along(results), function(k) run(paste("Model", k)))),
       cells = cells, numeric = c(FALSE, rep(TRUE, length(results))), rows = length(cells[[1]]))
}

build_collection <- function(items, style = "apa", contents = "all", digits = 2, first_table = 1, first_figure = 1, author = "", palette = "standard", grayscale = FALSE) {
  if (!length(items)) stop("The collection is empty. Open a result and press Save to collection.")
  settings <- manuscript_style(style)
  digits <- if (length(digits) == 1L && digits %in% 2:3) as.integer(digits) else 2L
  if (!contents %in% MANUSCRIPT_CONTENTS) contents <- "all"
  with_text <- contents %in% c("all", "text")
  table_at <- ms_counting(first_table); figure_at <- ms_counting(first_figure)
  blocks <- list(); cited <- FALSE
  add <- function(x) blocks <<- c(blocks, x)
  if (with_text) add(list(ms_heading("Results", settings)))
  for (item in items) {
    results <- if (item$kind == "comparison") item$results else list(item$result)
    if (item$kind == "comparison") {
      if (contents == "figure") next
      if (with_text) add(list(ms_subheading(item$title, settings, unlist(lapply(results, ms_data_names)))))
      table <- if (contents != "text") comparison_table(results, settings, digits)
      if (with_text) {
        words <- sprintf("%s models were compared.", sentence_case(c("two", "three", "four", "five")[length(results) - 1L]))
        add(list(list(type = "paragraph", runs = bind_values(runs(words, if (!is.null(table) && contents == "all") c(run(" "), ms_callout(settings, table_at, 1L, NULL)))))))
      }
      if (!is.null(table)) {
        add(list(number_table(table, table_at, settings))); table_at <- table_at + 1L
      }
      next
    }
    part <- manuscript_blocks(item$result, settings, contents, digits, table_at, figure_at, palette, grayscale, first = !cited)
    if (with_text) { add(list(ms_subheading(collection_title(item$result), settings, ms_data_names(item$result)))); cited <- TRUE }
    add(part)
    kinds <- vapply(part, `[[`, character(1), "type")
    table_at <- table_at + sum(kinds == "table"); figure_at <- figure_at + sum(kinds == "figure")
  }
  if (with_text && cited) add(manuscript_reference_blocks(settings))
  list(style = settings, blocks = blocks, author = ms_author(author), method = "collection", title = "Results")
}

# Items that arrive in a session file are checked for shape before they are
# trusted to be results.
validate_collection <- function(items) {
  bad <- function() stop("The saved collection is not readable.")
  if (!is.list(items) || length(items) > COLLECTION_LIMIT) bad()
  is_result <- function(r) is.list(r) && is.character(r$method) && length(r$method) == 1L && r$method %in% names(ANALYSES) && is.numeric(r$n_used) && is.list(r$extras) &&
    all(vapply(r[c("estimates", "tests", "fit")], function(t) is.null(t) || is.data.frame(t), logical(1)))
  for (item in items) {
    if (!is.list(item) || !is.character(item$title) || length(item$title) != 1L || !is.numeric(item$id) || !item$kind %in% c("result", "comparison")) bad()
    if (item$kind == "result" && !is_result(item$result)) bad()
    if (item$kind == "comparison" && (!is.list(item$results) || length(item$results) < 2L || !all(vapply(item$results, is_result, logical(1))))) bad()
  }
  invisible(items)
}
