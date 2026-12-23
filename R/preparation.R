# Labels, filters, and recodes -----------------------------------------------
#
# Two promises hold this file together. The loaded data is never changed, and
# whatever is done to the working copy can be repeated outside the app. Each
# step is kept as a small description of what was asked for. The R code is
# written from that description, and the app runs that same code, so the script
# a reader exports is not a retelling of what happened but the thing itself.
#
# A session file stores the descriptions and never the code. A file from a
# stranger can therefore ask for a filter, and cannot ask for anything else.

# Labels -------------------------------------------------------------------

LABEL_LIMIT <- 80L

# Returns the labels in use, named by column. A blank box or a label equal to
# its column name means no label.
clean_labels <- function(labels, columns) {
  if (!length(labels)) return(character(0))
  labels <- labels[names(labels) %in% columns]
  text <- trimws(gsub("[[:cntrl:]]+", " ", as.character(labels)))
  text[is.na(text)] <- ""
  keep <- nzchar(text) & text != names(labels)
  out <- stats::setNames(text[keep], names(labels)[keep])
  if (!length(out)) return(character(0))
  long <- nchar(out) > LABEL_LIMIT
  if (any(long)) stop(sprintf("Keep each label to %d characters. This one is too long: %s", LABEL_LIMIT, paste0(substr(out[long][1], 1, 40), "...")))
  if (any(grepl("[`\\\\]", out))) stop("A label cannot hold a backtick or a backslash, because R uses both to quote names.")
  final <- columns
  final[match(names(out), columns)] <- out
  twice <- unique(final[duplicated(final)])
  if (length(twice)) stop(sprintf("Every column needs its own label. This one would be used twice: %s.", twice[1]))
  out
}

# Labels a statistics package stored in the file. They are offered and not
# applied, because many are whole survey questions that would fill a table.
stored_labels <- function(data) {
  found <- vapply(data, function(x) {
    label <- attr(x, "label", exact = TRUE)
    if (is.character(label) && length(label) == 1L && !is.na(label)) label else ""
  }, character(1))
  found <- trimws(gsub("[`\\\\[:cntrl:]]+", " ", found))
  found <- found[nzchar(found)]
  too_long <- nchar(found) > LABEL_LIMIT
  found[too_long] <- paste0(substr(found[too_long], 1, LABEL_LIMIT - 3L), "...")
  found[!duplicated(found)]
}

# lavaan reads variable names out of a text model and has no way to quote one,
# so these methods run on the plain names and are relabeled afterward.
PLAIN_NAME_METHODS <- c("mediation", "cfa", "sem")

label_name <- function(x, labels) {
  hit <- match(x, names(labels))
  ifelse(is.na(hit), x, unname(labels)[hit])
}

# Labels go on before the analysis runs, as ordinary column names. Every
# sentence, table, and figure then uses them with no further help.
run_labeled_analysis <- function(method_id, data, roles, options = list(), labels = character(0)) {
  labels <- labels[names(labels) %in% names(data)]
  if (!length(labels)) return(run_analysis(method_id, data, roles, options))
  if (method_id %in% PLAIN_NAME_METHODS) {
    result <- relabel_paths(run_analysis(method_id, data, roles, options), labels)
    result$labels_late <- TRUE
  } else {
    renamed <- data
    names(renamed) <- label_name(names(data), labels)
    result <- run_analysis(method_id, renamed, lapply(roles, function(v) if (is.character(v)) label_name(v, labels) else v), options)
  }
  result$labels <- labels
  result
}

relabel_paths <- function(result, labels) {
  swap <- function(table) {
    if (!is.data.frame(table)) return(table)
    for (column in intersect(c("Left", "Right", "Item", "Variable"), names(table))) table[[column]] <- label_name(as.character(table[[column]]), labels)
    table
  }
  result$estimates <- swap(result$estimates)
  result$plot_data <- swap(result$plot_data)
  for (name in intersect(c("outcome", "exposure", "mediator", "controls"), names(result$extras))) result$extras[[name]] <- label_name(result$extras[[name]], labels)
  result
}

label_code <- function(result) {
  labels <- result$labels
  if (!length(labels) || isTRUE(result$labels_late)) return(character(0))
  c("# Use the printed labels as column names.",
    sprintf("names(df)[names(df) == %s] <- %s", r_str(names(labels)), r_str(unname(labels))), "")
}

# Column choices show the label with the column name behind it, so a reader can
# recognize either one.
label_choices <- function(choices, labels) {
  if (!length(labels) || !length(choices)) return(choices)
  shown <- names(choices) %||% as.character(choices)
  hit <- match(unname(choices), names(labels))
  shown[!is.na(hit)] <- sprintf("%s (%s)", unname(labels)[hit[!is.na(hit)]], unname(choices)[!is.na(hit)])
  stats::setNames(unname(choices), shown)
}

# Steps ----------------------------------------------------------------------

FILTER_OPERATORS <- c("is at least" = ">=", "is more than" = ">", "is at most" = "<=", "is less than" = "<", "equals" = "==", "does not equal" = "!=",
                      "is between" = "between")
STEP_KINDS <- c("Keep some rows" = "filter", "Rename or combine categories" = "recode", "Sort a number into bands" = "bands",
                "Treat a number as categories" = "categories")

number_text <- function(x) format(x, digits = 15, trim = TRUE, scientific = FALSE)

step_column <- function(data, column) {
  if (!is.character(column) || length(column) != 1L || !column %in% names(data)) stop("The column this step refers to is not in the data.")
  data[[column]]
}

new_column_name <- function(data, name, replacing = NULL) {
  name <- trimws(gsub("[[:cntrl:]]+", " ", as.character(name %||% "")))
  if (length(name) != 1L || is.na(name) || !nzchar(name)) stop("Give the new column a name.")
  if (nchar(name) > LABEL_LIMIT) stop(sprintf("Keep the column name to %d characters.", LABEL_LIMIT))
  if (name %in% setdiff(names(data), replacing)) stop(sprintf("A column called \"%s\" already exists. Choose another name.", name))
  name
}

# Checks what was typed and returns the description that is kept. Everything
# that could go wrong is refused here, in words, before any data is touched.
make_step <- function(data, kind, column, values = NULL, operator = NULL, name = NULL, cuts = NULL, band_names = NULL) {
  if (length(kind) != 1L || !kind %in% STEP_KINDS) stop("Choose what the step should do.")
  x <- step_column(data, column)
  if (kind == "filter") {
    if (identical(operator, "present")) return(list(kind = "filter", column = column, operator = "present"))
    if (is.numeric(x)) {
      if (!operator %in% FILTER_OPERATORS) stop("Choose how to compare the column with your number.")
      values <- suppressWarnings(as.numeric(values))
      needed <- if (operator == "between") 2L else 1L
      if (length(values) < needed || any(!is.finite(values[seq_len(needed)]))) stop(if (needed == 2L) "Enter both ends of the range." else "Enter a number to compare with.")
      values <- values[seq_len(needed)]
      if (needed == 2L) values <- sort(values)
      return(list(kind = "filter", column = column, operator = operator, values = values))
    }
    if (inherits(x, c("Date", "POSIXt"))) stop("Rows cannot be filtered by a date yet. Filter by a number or a category column.")
    values <- as.character(values)
    if (!length(values)) stop("Choose at least one category to keep.")
    if (!all(values %in% as.character(x))) stop("One of those categories is not in the column.")
    return(list(kind = "filter", column = column, operator = "in", values = unique(values)))
  }
  if (kind == "recode") {
    if (is.numeric(x)) stop("This column holds numbers. Sort it into bands, or treat it as categories first.")
    values <- unique(as.character(values))
    if (!length(values) || !all(values %in% as.character(x))) stop("Choose the categories to rename or combine.")
    new <- trimws(gsub("[[:cntrl:]]+", " ", as.character(name %||% "")))
    if (length(new) != 1L || !nzchar(new)) stop("Enter the new category name.")
    order <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(x[!is.na(x)])))
    if (new %in% setdiff(order, values)) stop(sprintf("\"%s\" is already a category. Select it as well to combine the two.", new))
    order[order %in% values] <- new
    return(list(kind = "recode", column = column, values = values, name = new, order = unique(order)))
  }
  if (kind == "bands") {
    if (!is.numeric(x)) stop("Bands need a column of numbers.")
    cuts <- suppressWarnings(as.numeric(trimws(strsplit(as.character(cuts %||% ""), "[,;]")[[1]])))
    if (!length(cuts) || any(!is.finite(cuts))) stop("Enter the starting number of each new band, separated by commas, such as 18, 35, 65.")
    cuts <- sort(unique(cuts))
    labels <- trimws(strsplit(paste(band_names %||% "", collapse = ","), ",", fixed = TRUE)[[1]]); labels <- labels[nzchar(labels)]
    if (!length(labels)) labels <- c(paste("Below", number_text(cuts[1])),
                                     if (length(cuts) > 1L) sprintf("%s to below %s", number_text(cuts[-length(cuts)]), number_text(cuts[-1])),
                                     paste(number_text(cuts[length(cuts)]), "and above"))
    if (length(labels) != length(cuts) + 1L) stop(sprintf("%d cut points make %d bands, so enter %d names or leave the names blank.", length(cuts), length(cuts) + 1L, length(cuts) + 1L))
    if (anyDuplicated(labels)) stop("Each band needs its own name.")
    return(list(kind = "bands", column = column, cuts = cuts, labels = labels, name = new_column_name(data, name)))
  }
  if (!is.numeric(x)) stop("This column already holds categories.")
  if (length(unique(x[!is.na(x)])) > 50L) stop("This column has more than 50 different numbers. Sort it into bands instead.")
  list(kind = "categories", column = column)
}

# The one place a step becomes R code. Every value passes through r_str() or a
# number format, so nothing typed or loaded can leave its quotes.
step_code <- function(step) {
  col <- sprintf("df[[%s]]", r_str(step$column))
  many <- function(x) if (is.numeric(x)) sprintf("c(%s)", paste(number_text(x), collapse = ", ")) else sprintf("c(%s)", paste(r_str(x), collapse = ", "))
  switch(step$kind,
    filter = {
      test <- switch(step$operator, present = sprintf("!is.na(%s)", col), "in" = sprintf("%s %%in%% %s", col, many(step$values)),
                     between = sprintf("%s >= %s & %s <= %s", col, number_text(step$values[1]), col, number_text(step$values[2])),
                     sprintf("%s %s %s", col, step$operator, number_text(step$values[1])))
      c(sprintf("df <- df[which(%s), , drop = FALSE]", test), "df <- droplevels(df)")
    },
    recode = c(sprintf("recoded <- as.character(%s)", col), sprintf("recoded[recoded %%in%% %s] <- %s", many(step$values), r_str(step$name)),
               sprintf("%s <- factor(recoded, levels = %s)", col, many(step$order))),
    bands = sprintf("df[[%s]] <- cut(%s, breaks = c(-Inf, %s, Inf), labels = %s, right = FALSE)", r_str(step$name), col,
                    paste(number_text(step$cuts), collapse = ", "), many(step$labels)),
    categories = sprintf("%s <- factor(%s)", col, col))
}

step_words <- function(step, labels = character(0)) {
  name <- label_name(step$column, labels)
  switch(step$kind,
    filter = switch(step$operator, present = sprintf("Kept rows where %s is not blank", name),
                    "in" = sprintf("Kept rows where %s is %s", name, paste(step$values, collapse = " or ")),
                    between = sprintf("Kept rows where %s is between %s and %s", name, number_text(step$values[1]), number_text(step$values[2])),
                    sprintf("Kept rows where %s %s %s", name, names(FILTER_OPERATORS)[match(step$operator, FILTER_OPERATORS)], number_text(step$values[1]))),
    recode = if (length(step$values) == 1L) sprintf("Renamed %s to %s in %s", step$values, step$name, name)
      else sprintf("Combined %s into %s in %s", paste(step$values, collapse = " and "), step$name, name),
    bands = sprintf("Sorted %s into %d bands as %s", name, length(step$labels), step$name),
    categories = sprintf("Treated %s as categories", name))
}

apply_steps <- function(data, steps) {
  attributes_kept <- lapply(data, attr, "label")
  for (n in seq_along(steps)) {
    step <- steps[[n]]
    step_column(data, step$column)
    shelf <- new.env(parent = baseenv())
    shelf$df <- data
    eval(parse(text = step_code(step)), envir = shelf)
    data <- shelf$df
    if (!nrow(data)) stop(sprintf("No rows are left after this step: %s.", step_words(step)))
  }
  rownames(data) <- NULL
  for (name in intersect(names(attributes_kept), names(data))) attr(data[[name]], "label") <- attributes_kept[[name]]
  data
}

# Used on steps that arrive in a session file. The fields are checked one by
# one, because the code writer above trusts the shapes it is given.
validate_steps <- function(steps, columns) {
  bad <- function() stop("The saved preparation steps are not readable.")
  if (!is.list(steps)) bad()
  text <- function(x, n = NULL) is.character(x) && length(x) >= 1L && !anyNA(x) && (is.null(n) || length(x) == n)
  number <- function(x) is.numeric(x) && length(x) >= 1L && all(is.finite(x))
  for (step in steps) {
    if (!is.list(step) || !text(step$kind, 1L) || !step$kind %in% STEP_KINDS || !text(step$column, 1L) || !step$column %in% columns) bad()
    fine <- switch(step$kind,
      filter = text(step$operator, 1L) && (step$operator == "present" || (step$operator == "in" && text(step$values)) ||
        (step$operator %in% FILTER_OPERATORS && number(step$values) && length(step$values) == if (step$operator == "between") 2L else 1L)),
      recode = text(step$values) && text(step$name, 1L) && text(step$order),
      bands = number(step$cuts) && !is.unsorted(step$cuts, strictly = TRUE) && text(step$labels, length(step$cuts) + 1L) && text(step$name, 1L),
      categories = TRUE)
    if (!isTRUE(fine)) bad()
    if (step$kind == "bands") columns <- c(columns, step$name)
  }
  invisible(steps)
}

preparation_code <- function(result) {
  steps <- result$preparation$steps
  if (!length(steps)) return(character(0))
  c("# Prepare the rows and columns the same way the app did.", unlist(lapply(steps, step_code)), "")
}

# A sentence for the methods paragraph, because a reader of the paper needs to
# know that rows were set aside before the analysis saw them.
preparation_sentence <- function(result) {
  steps <- result$preparation$steps
  if (!length(steps)) return(NULL)
  words <- vapply(steps, step_words, character(1), labels = result$labels %||% character(0))
  words <- paste0(tolower(substr(words, 1, 1)), substring(words, 2))
  rows <- result$preparation
  sprintf("Before the analysis we %s. That left %s of %s rows.", join_words(words), format(rows$after, big.mark = ","), format(rows$before, big.mark = ","))
}

# Readable headings ----------------------------------------------------------
#
# Engines name their columns for code. The page prints them for people. Only
# names on this list change, so a reader's own column is never reworded.
SCREEN_HEADINGS <- c(
  Omega_squared = "Omega squared", Partial_eta_squared = "Partial eta squared", Effect_name = "Effect size", Std_error = "Std. error", SE = "Std. error",
  Adjusted_p = "Adjusted p", Margin_low = "Lower margin", Margin_high = "Upper margin", Variable_1 = "Variable 1", Variable_2 = "Variable 2", BF10 = "Bayes factor",
  Sum_squares = "Sum of squares", Mean_square = "Mean square", Approx_F = "Approx. F", Num_df = "Numerator df", Den_df = "Denominator df", df1 = "df 1", df2 = "df 2",
  Within_SS = "Within sum of squares", Mean_membership = "Mean membership", Training_share = "Training share", Item_rest_correlation = "Item-rest correlation",
  Alpha_if_removed = "Alpha if removed", Observed_agreement = "Observed agreement", Chance_agreement = "Chance agreement", Prediction_lower = "Prediction lower",
  Prediction_upper = "Prediction upper", Standardized_difference = "Standardized difference", Missing_information = "Missing information",
  Complete_rows_only = "Complete rows only", grp = "Group", var1 = "Term", var2 = "Second term", vcov = "Variance", sdcor = "SD or correlation", chisq = "Chi-square",
  "Sum Sq" = "Sum of squares", "Mean Sq" = "Mean square", "Pr(>F)" = "p", N = "Rows"
)

readable_headings <- function(table) {
  if (!is.data.frame(table)) return(table)
  hit <- match(names(table), names(SCREEN_HEADINGS))
  names(table)[!is.na(hit)] <- unname(SCREEN_HEADINGS)[hit[!is.na(hit)]]
  table
}
