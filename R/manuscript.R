# Manuscript export: styles and content ------------------------------------
#
# This file turns a finished result into a neutral list of headings,
# paragraphs, tables, figures, and references, already worded and numbered for
# one style manual. The writers in manuscript_writers.R only lay that list out.
# Keeping the two apart is what stops a Word file and a PNG of the same table
# from disagreeing about a decimal place.
#
# APA, AMA, and IEEE give rules for statistics. MLA and Chicago mostly govern
# layout and citation, so numbers in those two follow the APA pattern, and the
# page says so.

MANUSCRIPT_STYLES <- list(
  apa = list(
    label = "APA, 7th edition", size = 12, table_size = 11, spacing = 2, indent = 0.5,
    heading_align = "center", heading_upper = FALSE, title_case = TRUE,
    head_align = "center", head_bold = FALSE, body_align = "center",
    drop_zero = c("p", "bounded"), p_symbol = "p", interval = "brackets", double_rule = FALSE,
    references = "References",
    about = "Table and figure numbers in bold, titles in italics on the line below, and notes underneath."
  ),
  mla = list(
    label = "MLA, 9th edition", size = 12, table_size = 12, spacing = 2, indent = 0.5,
    heading_align = "left", heading_upper = FALSE, title_case = TRUE,
    head_align = "left", head_bold = FALSE, body_align = "left",
    drop_zero = c("p", "bounded"), p_symbol = "p", interval = "brackets", double_rule = FALSE,
    references = "Works Cited",
    about = "Table label and title above, figure caption below, last name and page number in the header. MLA sets no rules for statistics, so numbers follow the APA pattern."
  ),
  chicago = list(
    label = "Chicago, author-date", size = 12, table_size = 11, spacing = 2, indent = 0.5,
    heading_align = "center", heading_upper = FALSE, title_case = FALSE,
    head_align = "left", head_bold = FALSE, body_align = "right",
    drop_zero = c("p", "bounded"), p_symbol = "p", interval = "brackets", double_rule = FALSE,
    references = "References",
    about = "Number and title on one line above each table, figure captions below, titles in sentence case. Numbers follow the APA pattern."
  ),
  ama = list(
    label = "AMA, 11th edition", size = 12, table_size = 10, spacing = 2, indent = 0.5,
    heading_align = "left", heading_upper = FALSE, title_case = TRUE,
    head_align = "left", head_bold = TRUE, body_align = "left",
    drop_zero = "p", p_symbol = "P", interval = "to", double_rule = FALSE,
    references = "References",
    about = "Bold column headings, left-set_side cells, a capital italic P, intervals written with \"to\", and numbered references."
  ),
  ieee = list(
    label = "IEEE", size = 10, table_size = 8, spacing = 1.1, indent = 0.2,
    heading_align = "center", heading_upper = TRUE, title_case = FALSE,
    head_align = "center", head_bold = FALSE, body_align = "center",
    drop_zero = character(0), p_symbol = "p", interval = "brackets", double_rule = TRUE,
    references = "References",
    about = "Roman numerals and capitals for table titles, Fig. captions below, zeros kept before the decimal point, and numbered references."
  )
)

# A paper is usually written around its own text, so each part can also be
# taken alone.
MANUSCRIPT_CONTENTS <- c(
  "Whole results section" = "all", "Tables" = "tables", "Figure" = "figure", "Results text" = "text"
)

MANUSCRIPT_DOCUMENTS <- c("Word" = "docx", "PDF" = "pdf", "HTML" = "html", "LaTeX" = "tex")
MANUSCRIPT_IMAGES <- c("PNG" = "png", "TIFF" = "tiff", "JPEG" = "jpg", "SVG" = "svg", "EPS" = "eps")

# An unknown name falls back to APA, so a style saved by a later release
# cannot stop an export in this one.
manuscript_style <- function(id) {
  id <- if (length(id) == 1L && id %in% names(MANUSCRIPT_STYLES)) id else "apa"
  c(list(id = id), MANUSCRIPT_STYLES[[id]])
}

# Formatted text -----------------------------------------------------------
#
# A piece of text is a list of runs, each with its own weight, slant, and
# position. Symbols need this: only the letter in "F(2, 147)" is italic.

# `i` and `b` are slant and weight, and `v` raises or lowers the piece.
run <- function(text, i = FALSE, b = FALSE, v = "") {
  list(list(t = enc2utf8(as.character(text)), i = i, b = b, v = v))
}
it <- function(text) run(text, i = TRUE)

# Joins runs and plain strings into one list of runs.
runs <- function(...) {
  out <- list()
  for (piece in list(...)) {
    if (is.null(piece)) next
    out <- c(out, if (is.list(piece)) piece else run(paste(piece, collapse = "")))
  }
  out
}

join_runs <- function(pieces, separator = ", ") {
  out <- list()
  for (n in seq_along(pieces)) out <- c(out, if (n > 1L) run(separator), runs(pieces[[n]]))
  out
}

# Changes weight or slant without disturbing raised and lowered pieces.
restyle_runs <- function(x, i = NULL, b = NULL) {
  lapply(x, function(r) {
    if (!is.null(i)) r$i <- i
    if (!is.null(b)) r$b <- b
    r
  })
}

runs_plain <- function(x) paste(vapply(x, `[[`, character(1), "t"), collapse = "")

SQUARED <- "\u00b2"
MINUS <- "\u2212"

# Numbers ------------------------------------------------------------------

# A value that would round to zero keeps two significant figures, because a
# slope printed as 0.00 tells the reader nothing. Very large and very small
# values move to powers of ten for the same reason.
ms_number <- function(x, style, digits = 2, bounded = FALSE) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1L || is.na(x)) return(runs(""))
  if (!is.finite(x)) return(runs(if (x < 0) MINUS else "", "\u221e"))
  size <- abs(x)
  if (size >= 1e6 || (size > 0 && size < 1e-4)) {
    power <- floor(log10(size))
    lead <- formatC(x / 10^power, digits = digits, format = "f")
    if (abs(as.numeric(lead)) >= 10) {
      power <- power + 1
      lead <- formatC(x / 10^power, digits = digits, format = "f")
    }
    return(runs(sub("-", MINUS, lead, fixed = TRUE), " \u00d7 10",
                run(sub("-", MINUS, as.character(power), fixed = TRUE), v = "sup")))
  }
  if (size > 0 && size < 0.5 * 10^-digits) digits <- 1L - floor(log10(size))
  text <- formatC(size, digits = digits, format = "f", big.mark = if (style$id == "ieee") "" else ",")
  if (bounded && "bounded" %in% style$drop_zero) text <- sub("^0[.]", ".", text)
  negative <- x < 0 && grepl("[1-9]", text)
  runs(paste0(if (negative) MINUS else "", text))
}

# IEEE leaves the comma out of thousands, and the other manuals keep it.
ms_count <- function(x, style) {
  runs(format(round(as.numeric(x)), big.mark = if (style$id == "ieee") "" else ",", scientific = FALSE, trim = TRUE))
}

# Degrees of freedom are whole for most tests and fractional after a Welch or
# Greenhouse-Geisser correction.
ms_df <- function(x, style) {
  if (is.na(x)) return(runs(""))
  if (abs(x - round(x)) < 0.005) ms_count(x, style) else ms_number(x, style, 2)
}

# Returns the comparison sign apart from the number so that a table can print
# "<.001" and a sentence can print "p < .001" from the same rule.
ms_p_parts <- function(p, style) {
  if (length(p) != 1L || is.na(p)) return(NULL)
  zero <- function(text) if ("p" %in% style$drop_zero) sub("^0", "", text) else text
  if (p < 0.001) return(list(sign = "<", text = zero("0.001")))
  if (style$id == "ama") {
    if (p > 0.99) return(list(sign = ">", text = zero("0.99")))
    # AMA asks for two digits above .01, except where rounding would hide which
    # side of .05 the value falls on.
    near <- p >= 0.045 && p < 0.05
    return(list(sign = "=", text = zero(formatC(p, digits = if (p < 0.01 || near) 3 else 2, format = "f"))))
  }
  if (p > 0.999) return(list(sign = ">", text = zero("0.999")))
  list(sign = "=", text = zero(formatC(p, digits = 3, format = "f")))
}

ms_p_cell <- function(p, style) {
  parts <- ms_p_parts(p, style)
  if (is.null(parts)) return(runs(""))
  runs(if (parts$sign == "=") "" else paste0(parts$sign, " "), parts$text)
}

ms_p_text <- function(p, style) {
  parts <- ms_p_parts(p, style)
  if (is.null(parts)) return(NULL)
  runs(it(style$p_symbol), sprintf(" %s %s", parts$sign, parts$text))
}

# AMA writes "to" between the bounds because a hyphen beside a negative bound
# is easy to misread.
ms_interval <- function(lower, upper, style, digits = 2, bounded = FALSE) {
  if (is.na(lower) || is.na(upper)) return(runs(""))
  low <- ms_number(lower, style, digits, bounded)
  high <- ms_number(upper, style, digits, bounded)
  if (style$interval == "to") runs(low, " to ", high) else runs("[", low, ", ", high, "]")
}

# Titles -------------------------------------------------------------------

SMALL_WORDS <- c("a", "an", "and", "as", "at", "but", "by", "for", "from", "in", "nor", "of", "on", "or", "the", "to", "with")

# Column names belong to the reader and are never recapitalized. Any word that
# holds a digit, a period, an underscore, or a capital past its first letter is
# left alone, along with every word of a name passed in `keep`. The lone t of a
# t test stays lowercase in every manual.
ms_title <- function(text, style, keep = character(0)) {
  if (!style$title_case) return(text)
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  kept <- unlist(strsplit(keep, " ", fixed = TRUE))
  for (n in seq_along(words)) {
    word <- words[n]
    if (word %in% c(kept, "t") || sub("[,:]$", "", word) %in% kept || grepl("[0-9._]|.[A-Z]", sub("[,:]$", "", word))) next
    if (n > 1L && n < length(words) && word %in% SMALL_WORDS) next
    # APA and AMA capitalize both halves of a hyphenated word.
    parts <- strsplit(word, "-", fixed = TRUE)[[1]]
    minor <- seq_along(parts) > 1L & parts %in% SMALL_WORDS
    parts[!minor] <- sentence_case(parts[!minor])
    words[n] <- paste(parts, collapse = "-")
  }
  paste(words, collapse = " ")
}

# Where a number and title sit, and how they are set, for each manual. Every
# writer calls this one function.
ms_caption <- function(kind, number, title, style, keep = character(0)) {
  title <- ms_title(title, style, keep)
  table <- identical(kind, "table")
  stop_mark <- if (grepl("[.?!]$", title)) "" else "."
  label <- paste(if (table) "Table" else "Figure", number)
  switch(style$id,
    apa = list(above = TRUE, side = "left", lines = list(run(label, b = TRUE), it(title))),
    mla = if (table) list(above = TRUE, side = "left", lines = list(run(label), run(title)))
          else list(above = FALSE, side = "center", lines = list(run(sprintf("Fig. %s. %s%s", number, title, stop_mark)))),
    chicago = list(above = table, side = "left", lines = list(runs(run(paste0(label, "."), b = TRUE), " ", title))),
    ama = list(above = TRUE, side = "left", lines = list(run(sprintf("%s. %s", label, title), b = TRUE))),
    ieee = if (table) list(above = TRUE, side = "center",
                           lines = list(run(paste("TABLE", as.character(utils::as.roman(number)))), run(toupper(title))))
           else list(above = FALSE, side = "left", lines = list(run(sprintf("Fig. %s. %s%s", number, title, stop_mark))))
  )
}

# The Bayes factor symbol keeps its subscript inside a sentence too.
subscript_bf <- function(x) {
  out <- list()
  for (r in x) {
    parts <- strsplit(paste0(r$t, " "), "BF10", fixed = TRUE)[[1]]
    for (n in seq_along(parts)) {
      if (n > 1L) out <- c(out, BF_SYMBOL())
      text <- if (n == length(parts)) sub(" $", "", parts[n]) else parts[n]
      if (nzchar(text)) out[[length(out) + 1L]] <- utils::modifyList(r, list(t = text))
    }
  }
  out
}

# A symbol, its sign, and its value stay together at the end of a line.
bind_values <- function(x) {
  lapply(x, function(r) {
    r$t <- gsub(" ([=<>]) ", "\u00a0\\1\u00a0", r$t)
    r
  })
}

ms_note <- function(body, abbreviations, style) {
  if (length(abbreviations)) {
    listed <- if (style$id == "ama") {
      runs("Abbreviations: ", paste(names(abbreviations), abbreviations, sep = ", ", collapse = "; "), ".")
    } else {
      runs(paste(names(abbreviations), abbreviations, sep = " = ", collapse = "; "), ".")
    }
    listed <- subscript_bf(listed)
  } else listed <- NULL
  if (is.null(body) && is.null(listed)) return(list())
  if (style$id == "ama") return(Filter(length, list(listed, body)))
  label <- switch(style$id, apa = it("Note. "), chicago = runs(it("Note:"), " "), mla = run("Note: "), ieee = NULL)
  list(runs(label, body, if (!is.null(body) && !is.null(listed)) " ", listed))
}

# Symbols ------------------------------------------------------------------

# Values that cannot pass 1 lose the zero before the decimal point in APA.
# Effect sizes such as Cohen's d can pass 1, so they are not listed.
BOUNDED_COLUMNS <- c(
  "Correlation", "Omega_squared", "Partial_eta_squared", "Proportion", "Difference_p",
  "Item_rest_correlation", "Observed_agreement", "Chance_agreement", "Cumulative", "Explained",
  "Training_share", "Mean_membership", "Missing_information", "Reference", "Epsilon", "Communality", "Uniqueness"
)

# The letter each method's test statistic goes by in print. R calls the signed
# rank statistic V, and that name is kept because other programs report a
# different quantity under T or W.
STATISTIC_SYMBOLS <- c(
  one_sample_t = "t", independent_t = "t", paired_t = "t", equivalence = "t", partial_correlation = "t",
  survey_linear = "t", survey_logistic = "t", pooled_linear = "t", pooled_logistic = "t",
  linear_regression = "t", moderation = "t", hlm_linear = "t", growth_model = "t",
  one_way_anova = "F", welch_anova = "F", repeated_anova = "F", factorial_anova = "F", manova = "F",
  mann_whitney = "U", paired_wilcoxon = "V", kruskal_wallis = "H", friedman = "chi", chi_square = "chi",
  mcnemar = "chi", one_proportion = "chi", two_proportions = "chi",
  logistic_regression = "z", multinomial_regression = "z", ordinal_regression = "z", poisson_regression = "z",
  negative_binomial = "z", hlm_logistic = "z", cox_regression = "z", time_series = "z", mediation = "z"
)

ms_statistic_symbol <- function(method) {
  symbol <- unname(STATISTIC_SYMBOLS[method])
  if (is.na(symbol)) return(NULL)
  if (symbol == "chi") return(runs(it("\u03c7"), SQUARED))
  it(symbol)
}

# Ratio models store their coefficients already exponentiated, so the heading
# has to say ratio. Calling one b would invite a reader to exponentiate twice.
ms_estimate_symbol <- function(method) {
  if (method %in% c("linear_regression", "moderation", "hlm_linear", "growth_model", "survey_linear", "pooled_linear")) return(it("b"))
  if (method %in% RATIO_METHODS) return(run(ms_ratio_short(method)))
  if (method == "partial_correlation") return(it("r"))
  if (method == "chi_square") return(runs("Cram\u00e9r\u2019s ", it("V")))
  if (method == "repeated_anova") return(runs("partial ", it("\u03b7"), SQUARED))
  if (method == "agreement") return(it("\u03ba"))
  NULL
}

ms_ratio_short <- function(method) {
  switch(ratio_noun(method), "hazard ratio" = "HR", "rate ratio" = "RR", "OR")
}

# The name on the record is matched exactly. An effect size this list has not
# met is printed under its full name and not guessed at.
ms_effect_symbol <- function(name) {
  switch(as.character(name),
    "Cohen's d" = runs("Cohen\u2019s ", it("d")),
    "Cohen's dz" = runs("Cohen\u2019s ", it("d"), run("z", v = "sub")),
    "Hedges' g" = runs("Hedges\u2019 ", it("g")),
    run(name))
}

# The subscript says which way the ratio runs: difference over no difference.
BF_SYMBOL <- function() runs(run("BF"), run("10", v = "sub"))

# Bayes factors past a thousand carry no extra meaning in their digits, and the
# app already reports them that way on screen.
ms_bf <- function(x, style) {
  if (is.na(x)) return(runs(""))
  if (x > 1000) return(runs("> ", ms_count(1000, style)))
  if (x < 0.001) return(runs("< 0.001"))
  ms_number(x, style, 2)
}

# Table columns ------------------------------------------------------------

# Headings that are symbols in print. Names left out of this list are printed
# as they stand.
COLUMN_LABELS <- list(
  N = it("n"), Mean = it("M"), SD = it("SD"), Median = it("Mdn"), IQR = run("IQR"), SE = it("SE"),
  df1 = runs(it("df"), run("1", v = "sub")), df2 = runs(it("df"), run("2", v = "sub")), df = it("df"), Df = it("df"),
  Num_df = runs(it("df"), run("1", v = "sub")), Den_df = runs(it("df"), run("2", v = "sub")),
  z = it("z"), Q1 = it("Q1"), Q3 = it("Q3"), Omega_squared = runs(it("\u03c9"), SQUARED),
  Partial_eta_squared = runs("Partial ", it("\u03b7"), SQUARED), Correlation = it("r"),
  Sum_squares = it("SS"), Mean_square = it("MS"), Approx_F = it("F"), Within_SS = runs("Within ", it("SS")),
  Epsilon = it("\u03b5"), Item_rest_correlation = runs("Item-rest ", it("r")), Pillai = runs("Pillai\u2019s ", it("V")),
  Alpha_if_removed = runs(it("\u03b1"), " if removed"), Standardized = it("\u03b2"),
  Missing_information = run("FMI"), Standardized_difference = run("SMD"), Complete_rows_only = run("Complete rows only"),
  Chi_square = runs(it("\u03c7"), SQUARED), Restricted_mean = run("Restricted mean"),
  Variable_1 = run("Variable 1"), Variable_2 = run("Variable 2"), Margin_low = run("Lower margin"), Margin_high = run("Upper margin"),
  Training_share = run("Training share"), Mean_membership = run("Mean membership"),
  Observed_agreement = run("Observed agreement"), Chance_agreement = run("Chance agreement"),
  Variance_covariance = run("Variance or covariance"), SD_correlation = run("SD or correlation"), Second_term = run("Second term")
)

# Engines hand over some tables under the names R gave them. They are renamed
# once here so that every rule above can recognize them.
COLUMN_ALIASES <- c(
  "Sum Sq" = "Sum_squares", "Mean Sq" = "Mean_square", "F value" = "Approx_F", "Pr(>F)" = "p",
  chisq = "Chi_square", grp = "Group", var1 = "Term", var2 = "Second_term", vcov = "Variance_covariance", sdcor = "SD_correlation",
  "Restricted mean survival time" = "Restricted_mean", "Standard error of the restricted mean" = "SE"
)

# Leaves only the names in this list looking like headings from the app. Any
# other name is the reader's own and is printed exactly as it was typed.
ms_rename <- function(data) {
  names(data) <- ifelse(names(data) %in% names(COLUMN_ALIASES), COLUMN_ALIASES[names(data)], names(data))
  names(data)[grepl("lower bound for the median$", names(data))] <- "Lower"
  names(data)[grepl("upper bound for the median$", names(data))] <- "Upper"
  if ("Median survival time" %in% names(data)) {
    first <- c("Group", "Rows", "Events", "Median survival time", "Lower", "Upper")
    data <- data[, c(intersect(first, names(data)), setdiff(names(data), first)), drop = FALSE]
  }
  data
}

ms_column_label <- function(name, method, style) {
  if (identical(name, "Statistic")) return(ms_statistic_symbol(method) %||% run("Statistic"))
  if (identical(name, "Estimate")) return(ms_estimate_symbol(method) %||% run("Estimate"))
  if (name %in% c("p", "Adjusted_p")) {
    return(runs(if (name == "Adjusted_p") "Adjusted ", it(style$p_symbol), if (style$id == "ama") " value"))
  }
  if (name %in% c("Std. error", "Std_error")) return(it("SE"))
  COLUMN_LABELS[[name]] %||% run(name)
}

# Printed without decimals. Listed by name, because a column of measurements
# that all happen to be whole numbers is still a column of measurements.
COUNT_COLUMNS <- c("N", "Count", "Rows", "Missing", "Complete", "Events")

# Factor terms arrive from R with the column and the level run together, as in
# "Speciesversicolor". The longest matching predictor wins, so a column named
# "age" does not claim a term that belongs to "agegroup".
ms_term <- function(term, predictors) {
  if (is.na(term)) return("")
  if (term == "(Intercept)") return("Intercept")
  if (!length(predictors) || term %in% predictors) return(term)
  clean <- gsub("`", "", term, fixed = TRUE)
  if (clean %in% predictors) return(clean)
  parts <- strsplit(clean, ":", fixed = TRUE)[[1]]
  if (length(parts) > 1L && !any(grepl(":", predictors, fixed = TRUE))) {
    return(paste(vapply(parts, ms_term, character(1), predictors = predictors), collapse = " \u00d7 "))
  }
  found <- predictors[startsWith(clean, predictors)]
  if (!length(found)) return(clean)
  found <- found[which.max(nchar(found))]
  paste0(found, ": ", substr(clean, nchar(found) + 1L, nchar(clean)))
}

# Turns one data frame into header runs and cell runs. A lower and upper bound
# become a single interval column, as every manual prefers.
#
# `literal` marks a table whose headings are the reader's own categories or
# columns, such as a grid of counts. Nothing in it is given a symbol, or a
# category named "df" would turn into degrees of freedom.
ms_table_body <- function(data, result, style, digits = 2, literal = FALSE) {
  method <- result$method
  if (literal) {
    whole <- all(vapply(data, function(v) !is.numeric(v) || all(is.na(v) | v == round(v)), logical(1)))
    return(list(
      headers = lapply(names(data), run),
      cells = lapply(data, function(v) {
        if (!is.numeric(v)) return(lapply(as.character(v), run))
        lapply(v, function(x) if (is.na(x)) run("") else if (whole) ms_count(x, style) else ms_number(x, style, digits))
      }),
      numeric = unname(vapply(data, is.numeric, logical(1))), rows = nrow(data)))
  }
  data <- ms_rename(data)
  level <- interval_width(result)
  predictors <- unique(c(result$extras$predictors, result$extras$focal, result$extras$moderator,
                         result$extras$controls, result$extras$group, result$extras$factors))
  # An effect size travels as a value beside its name. The name becomes the
  # heading so the pair takes one column.
  if (all(c("Effect", "Effect_name") %in% names(data)) && is.numeric(data$Effect)) {
    if (all(is.na(data$Effect))) data$Effect <- NULL
    else attr(data, "effect_label") <- ms_effect_symbol(data$Effect_name[1])
    data$Effect_name <- NULL
  }
  effect_label <- attr(data, "effect_label")
  ratio_bounded <- method %in% c("partial_correlation", "correlation", "agreement", "chi_square", "repeated_anova", "one_proportion")
  headers <- list(); cells <- list(); numeric <- logical(0)
  names_left <- names(data)
  add <- function(header, column, is_number) {
    headers[[length(headers) + 1L]] <<- header
    cells[[length(cells) + 1L]] <<- column
    numeric[length(numeric) + 1L] <<- is_number
  }
  for (name in names_left) {
    values <- data[[name]]
    if (all(is.na(values) | !nzchar(as.character(values)))) next
    if (name == "Upper" && "Lower" %in% names_left) next
    if (name == "Lower" && "Upper" %in% names_left) {
      add(runs(sprintf("%s%% CI", level)),
          lapply(seq_len(nrow(data)), function(n) ms_interval(data$Lower[n], data$Upper[n], style, digits, ratio_bounded)), TRUE)
      next
    }
    if (name == "Prediction_upper") next
    if (name == "Prediction_lower") {
      add(runs(sprintf("%s%% PI", level)),
          lapply(seq_len(nrow(data)), function(n) ms_interval(data$Prediction_lower[n], data$Prediction_upper[n], style, digits)), TRUE)
      next
    }
    if (method == "correlation" && name == "Statistic" && identical(result$extras$cor_method, "pearson")) {
      add(it("t"), lapply(values, ms_number, style = style, digits = digits), TRUE)
      next
    }
    header <- if (name == "Effect" && !is.null(effect_label)) effect_label
      else if (name == "BF10") BF_SYMBOL() else ms_column_label(name, method, style)
    if (!is.numeric(values)) {
      text <- as.character(values)
      if (name == "Term") text <- vapply(trimws(text), ms_term, character(1), predictors = predictors, USE.NAMES = FALSE)
      text[is.na(text)] <- ""
      text <- sub("^GLOBAL$", "Global", trimws(text))
      add(header, lapply(text, run), FALSE)
      next
    }
    column <- if (name %in% c("p", "Adjusted_p")) lapply(values, ms_p_cell, style = style)
      else if (name == "BF10") lapply(values, ms_bf, style = style)
      else if (name %in% c("df", "Df", "df1", "df2", "Num_df", "Den_df")) lapply(values, ms_df, style = style)
      else if (name %in% COUNT_COLUMNS) lapply(values, function(v) if (is.na(v)) run("") else ms_count(v, style))
      else {
        # Shares are stored as fractions. Printed as percentages they need no
        # rule about zeros at all.
        percent <- name == "Percent"
        bounded <- name %in% BOUNDED_COLUMNS || (name == "Estimate" && ratio_bounded)
        lapply(values, function(v) ms_number(if (percent) 100 * v else v, style, if (percent) 1 else digits, bounded))
      }
    if (name == "Percent") header <- run("%")
    add(header, column, TRUE)
  }
  list(headers = headers, cells = cells, numeric = numeric, rows = nrow(data))
}

# Only abbreviations that appear in the headings are explained, so a note never
# defines something the table does not use.
ms_abbreviations <- function(body, method) {
  heads <- vapply(body$headers, runs_plain, character(1))
  known <- c(CI = "confidence interval", PI = "prediction interval", OR = "odds ratio", RR = "rate ratio", HR = "hazard ratio",
             IQR = "interquartile range", FMI = "fraction of missing information", SMD = "standardized mean difference", BF10 = "Bayes factor for a difference or association against none")
  used <- vapply(names(known), function(k) any(grepl(paste0("(^|[^A-Za-z])", k, "$"), heads)), logical(1))
  known[used]
}

# Which tables a result needs ----------------------------------------------

# Every name the reader typed or loaded, which titles must leave alone.
ms_data_names <- function(result) {
  picked <- unlist(result$extras[c("outcome", "group", "within", "id", "before", "after", "variables", "predictors", "x", "y",
                                   "row", "column", "cluster", "time", "exposure", "mediator", "focal", "moderator", "factors",
                                   "outcomes", "split", "effect", "event", "rater_1", "rater_2", "status", "controls")])
  unique(as.character(picked[!is.na(picked) & nzchar(picked)]))
}

# Group sizes, means, and spreads. A comparison cannot be judged or pooled in a
# later meta-analysis without them, and every manual expects them in print.
group_summary_table <- function(result) {
  data <- result$plot_data
  extras <- result$extras
  if (!is.data.frame(data)) return(NULL)
  summarize <- function(values, label) {
    values <- values[is.finite(values)]
    data.frame(Group = label, N = length(values), Mean = mean(values), SD = stats::sd(values),
               Median = stats::median(values), stringsAsFactors = FALSE)
  }
  if (result$method %in% c("paired_t", "paired_wilcoxon")) {
    columns <- c(extras$before, extras$after)
    if (!all(columns %in% names(data))) return(NULL)
    out <- do.call(rbind, lapply(columns, function(k) summarize(data[[k]], k)))
    names(out)[1] <- "Measure"
    return(out)
  }
  by <- switch(result$method, independent_t = , mann_whitney = , equivalence = , one_way_anova = , welch_anova = ,
               kruskal_wallis = extras$group, repeated_anova = , friedman = extras$within, NULL)
  if (is.null(by) || !all(c(by, extras$outcome) %in% names(data)) || !is.numeric(data[[extras$outcome]])) return(NULL)
  groups <- droplevels(factor(data[[by]]))
  out <- do.call(rbind, lapply(levels(groups), function(g) summarize(data[[extras$outcome]][groups == g], g)))
  names(out)[1] <- by
  out
}

# The engines store cell counts without row labels, so the grid is rebuilt from
# the labeled counts behind the figure.
cell_count_table <- function(result) {
  data <- result$plot_data
  if (!result$method %in% c("chi_square", "fisher_exact", "mcnemar", "agreement") || !is.data.frame(data) || ncol(data) < 3L) return(NULL)
  wide <- unclass(stats::xtabs(data[[3]] ~ data[[1]] + data[[2]]))
  out <- data.frame(rownames(wide), matrix(as.numeric(wide), nrow(wide)), stringsAsFactors = FALSE)
  names(out) <- c(result$extras$row %||% result$extras$before %||% result$extras$rater_1 %||% "Row", colnames(wide))
  out
}

# Tables an engine worked out and stored beside its main output, such as the
# pairwise comparisons after an ANOVA. The page and the exports both read them
# from here, so what the prose refers to can always be looked up.
supplementary_tables <- function(result) {
  extras <- result$extras
  out <- list()
  add <- function(title, table) {
    if (is.data.frame(table) && nrow(table)) out[[title]] <<- table
  }
  lead <- function(table, first) {
    if (!is.data.frame(table) || !first %in% names(table)) return(table)
    table[, c(first, setdiff(names(table), first)), drop = FALSE]
  }
  labeled <- function(table, heading) {
    if (!is.data.frame(table) || !nrow(table)) return(table)
    if (heading %in% names(table)) return(lead(table, heading))
    if (any(vapply(table, is.character, logical(1)))) return(table)
    named <- data.frame(rownames(table), table, check.names = FALSE, stringsAsFactors = FALSE)
    names(named)[1] <- heading
    rownames(named) <- NULL
    named
  }
  add("Group summaries", group_summary_table(result))
  add("Observed counts", cell_count_table(result))
  add("Pairwise comparisons", lead(extras$pairwise, "Contrast"))
  add("Group proportions", extras$proportions)
  add("Follow-up tests for each outcome", lead(lead(extras$univariate, "Term"), "Outcome"))
  add("Component loadings", labeled(extras$loadings, "Variable"))
  add("Cluster centers", labeled(extras$centers, "Cluster"))
  add("Communalities", labeled(extras$communalities, "Variable"))
  add("Variance components", extras$variance_components)
  add("Weighted and unweighted estimates", extras$unweighted)
  add("Pooled and complete-row estimates", extras$complete_case)
  add("Proportional hazards check", labeled(extras$proportional_hazards, "Term"))
  if (identical(result$method, "meta_analysis")) add("Studies", extras$studies)
  out
}

# In print, N counts cases. Repeated and clustered data hold several rows per
# case, so printing the row count as N would claim a larger study than was run.
ms_cases <- function(result) {
  id <- result$extras$id
  if (length(id) == 1L && is.data.frame(result$plot_data) && id %in% names(result$plot_data)) {
    return(length(unique(result$plot_data[[id]])))
  }
  clusters <- if (!is.null(result$fit) && "Metric" %in% names(result$fit)) result$fit$Value[result$fit$Metric == "Clusters"]
  if (length(clusters) == 1L && is.finite(clusters)) clusters else NULL
}

ms_size_note <- function(result, style) {
  cases <- ms_cases(result)
  if (!is.null(cases)) {
    unit <- if (is.null(result$extras$id)) " clusters." else " cases."
    return(runs(ms_count(result$n_used, style), " rows from ", ms_count(cases, style), unit))
  }
  runs(it(if (result$method == "meta_analysis") "k" else "N"), " = ", ms_count(result$n_used, style), ".")
}

# The outcome a title names. Methods with several outcomes get a title without
# one instead of a list that runs past the line.
ms_subject <- function(result) {
  extras <- result$extras
  outcome <- extras$outcome %||% extras$effect
  if (length(outcome) == 1L && nzchar(outcome)) outcome else NULL
}

# How each method reads inside a sentence. Written out because an article or a
# capital guessed from the name goes wrong often enough to be noticed.
METHOD_PHRASES <- c(
  descriptives = "summary statistics", frequencies = "counts and percentages", missingness = "a profile of missing data",
  one_sample_t = "a one-sample t test", independent_t = "an independent-samples t test", paired_t = "a paired-samples t test",
  mann_whitney = "a Mann-Whitney test", paired_wilcoxon = "a Wilcoxon signed-rank test", equivalence = "an equivalence test",
  one_way_anova = "a one-way ANOVA", welch_anova = "a Welch one-way ANOVA", kruskal_wallis = "a Kruskal-Wallis test",
  repeated_anova = "a repeated-measures ANOVA", chi_square = "a chi-square test of association", fisher_exact = "a Fisher exact test",
  mcnemar = "a McNemar test", one_proportion = "a one-sample proportion test", two_proportions = "a two-sample proportion test",
  factorial_anova = "a factorial ANOVA", friedman = "a Friedman test", correlation = "a set of pairwise correlations",
  partial_correlation = "a partial correlation", linear_regression = "a linear regression", moderation = "a moderation analysis",
  mediation = "a mediation analysis", logistic_regression = "a logistic regression", multinomial_regression = "a multinomial logistic regression",
  ordinal_regression = "an ordinal logistic regression", poisson_regression = "a Poisson regression",
  negative_binomial = "a negative binomial regression", classification_tree = "a classification tree", regression_tree = "a regression tree",
  random_forest_classification = "a random forest classification", random_forest_regression = "a random forest regression",
  nearest_neighbors = "a nearest-neighbors classification", elastic_net_classification = "an elastic-net classification",
  naive_bayes = "a naive Bayes classification", elastic_net_regression = "an elastic-net regression",
  dbscan_clustering = "a DBSCAN cluster analysis", hdbscan_clustering = "an HDBSCAN cluster analysis",
  manova = "a multivariate analysis of variance", pca = "a principal components analysis", kmeans_clustering = "a k-means cluster analysis",
  hierarchical_clustering = "a hierarchical cluster analysis", factor_analysis = "an exploratory factor analysis",
  reliability = "a scale reliability analysis", agreement = "an analysis of rater agreement", cfa = "a confirmatory factor analysis",
  sem = "a structural equation model", hlm_linear = "a multilevel linear model", hlm_logistic = "a multilevel logistic model",
  growth_model = "a multilevel growth model", kaplan_meier = "a Kaplan-Meier survival analysis",
  cox_regression = "a Cox proportional hazards model", time_series = "an ARIMA time-series model",
  meta_analysis = "a random-effects meta-analysis", table_one = "a comparison of group characteristics",
  survey_means = "weighted population estimates", survey_linear = "a weighted linear regression", survey_logistic = "a weighted logistic regression",
  pooled_linear = "a linear regression pooled over imputed copies", pooled_logistic = "a logistic regression pooled over imputed copies"
)

ms_method_phrase <- function(result) {
  if (result$method == "table_one" && !nzchar(result$extras$group)) return("a summary of the sample")
  phrase <- unname(METHOD_PHRASES[result$method])
  if (is.na(phrase)) paste("the method", method_name(result$method)) else phrase
}

SHORT_TITLES <- c(pooled_linear = "Pooled linear regression", pooled_logistic = "Pooled logistic regression")

ms_method_title <- function(result) if (result$method %in% names(SHORT_TITLES)) unname(SHORT_TITLES[result$method]) else sentence_case(sub("^(an?|the method) ", "", ms_method_phrase(result)))

# Main tables whose rows are something other than model estimates.
ESTIMATE_TITLES <- c(
  descriptives = "Descriptive statistics", frequencies = "Category counts", missingness = "Missing values by column",
  correlation = "Correlations between variables", classification_tree = "Observed and predicted categories",
  nearest_neighbors = "Observed and predicted categories", regression_tree = "Variable importance",
  random_forest_classification = "Variable importance", random_forest_regression = "Variable importance",
  naive_bayes = "Share of each category in the training rows", dbscan_clustering = "Cluster sizes", hdbscan_clustering = "Cluster sizes",
  kmeans_clustering = "Cluster sizes", hierarchical_clustering = "Cluster sizes", pca = "Variance explained by each component",
  factor_analysis = "Factor loadings", reliability = "Item statistics", agreement = "Agreement between the two raters",
  kaplan_meier = "Survival times", factorial_anova = "Factorial ANOVA", manova = "Multivariate analysis of variance",
  survey_means = "Population estimates", equivalence = "Difference and equivalence margins", mediation = "Mediation paths"
)

# In these methods the fit measures belong to the coefficient table and go in
# its note, which is where a reader of a regression table looks for them.
# The first table of most papers. Each characteristic says what its numbers are
# in its own row, since averages and counts share the same columns.
ms_table_one <- function(result, style, digits = 2) {
  extras <- result$extras; long <- extras$table_one; sets <- extras$sets
  median_shown <- identical(extras$center, "median")
  percent <- function(x) if (is.na(x)) run("") else ms_number(100 * x, style, 1)
  labels <- list(); cells <- lapply(sets, function(s) list()); gap <- list()
  push <- function(label, values, difference = NULL) {
    labels[[length(labels) + 1L]] <<- label
    for (k in seq_along(sets)) cells[[k]][[length(labels)]] <<- values[[k]]
    gap[[length(labels)]] <<- if (is.null(difference) || !is.finite(difference)) run("") else ms_number(difference, style, 2)
  }
  empty <- lapply(sets, function(s) run(""))
  for (v in extras$variables) {
    part <- long[long$Variable == v, , drop = FALSE]
    if (part$Kind[1] == "numeric") {
      label <- if (median_shown) runs(v, ", ", it("Mdn"), " (quartiles)") else runs(v, ", ", it("M"), " (", it("SD"), ")")
      push(label, lapply(sets, function(s) {
        r <- part[part$Set == s, ]
        if (median_shown) runs(ms_number(r$Median, style, digits), " (", ms_number(r$Q1, style, digits), " to ", ms_number(r$Q3, style, digits), ")")
        else runs(ms_number(r$Mean, style, digits), " (", ms_number(r$SD, style, digits), ")")
      }), extras$gaps[[v]])
    } else {
      push(runs(v, ", ", it("n"), " (%)"), empty, extras$gaps[[v]])
      for (level in unique(part$Level)) push(run(paste0("\u2003", level)), lapply(sets, function(s) {
        r <- part[part$Set == s & part$Level == level, ]
        if (!nrow(r)) runs("0 (0.0)") else runs(ms_count(r$Count, style), " (", percent(r$Percent), ")")
      }))
    }
    blank <- part[!duplicated(part$Set), ]
    if (any(blank$Missing > 0)) push(run("\u2003Missing"), lapply(sets, function(s) ms_count(blank$Missing[blank$Set == s], style)))
  }
  headers <- c(list(run("Characteristic")), lapply(seq_along(sets), function(k) runs(sets[k], " (", it("n"), " = ", ms_count(extras$sizes[[k]], style), ")")))
  body <- c(list(labels), cells)
  numeric <- c(FALSE, rep(TRUE, length(sets)))
  if (length(extras$gaps)) { headers <- c(headers, list(run("SMD"))); body <- c(body, list(gap)); numeric <- c(numeric, TRUE) }
  title <- if (nzchar(extras$group)) paste("Characteristics by", extras$group) else "Characteristics of the sample"
  note <- if (any(long$Missing > 0)) runs("Percentages leave out missing entries.")
  c(list(type = "table", title = title, keep = ms_data_names(result), note = ms_note(note, if (length(extras$gaps)) c(SMD = "standardized mean difference") else NULL, style)),
    list(headers = headers, cells = body, numeric = numeric, rows = length(labels)))
}

REGRESSION_TABLES <- c(
  "linear_regression", "moderation", "logistic_regression", "multinomial_regression", "ordinal_regression",
  "poisson_regression", "negative_binomial", "hlm_linear", "hlm_logistic", "growth_model", "cox_regression", "time_series",
  "survey_linear", "survey_logistic", "pooled_linear", "pooled_logistic"
)

# Fit tables mix counts, shares, and p-values in one column, so the format has
# to come from the name of the measure.
ms_fit_value <- function(metric, value, style, digits) {
  if (!is.finite(value)) return(NULL)
  if (grepl("( p|^p)$", metric)) return(ms_p_cell(value, style))
  if (metric %in% c("Rows used", "Complete rows", "Blank cells filled", "Completed copies", "Design degrees of freedom", "Clusters", "Events", "Items", "Studies", "Neighbors", "Observations", "Training rows", "Test rows")) return(ms_count(value, style))
  ms_number(value, style, digits, bounded = grepl("squared$|ccuracy|oncordance|alpha$|share of", metric) && !grepl("Tau", metric))
}

ms_fit_label <- function(metric) {
  switch(metric, "R squared" = runs(it("R"), SQUARED), "Adjusted R squared" = runs("adjusted ", it("R"), SQUARED),
         "Tau squared" = runs(it("\u03c4"), SQUARED), "I squared" = runs(it("I"), SQUARED),
         run(if (grepl("^[A-Z][a-z]", metric)) paste0(tolower(substr(metric, 1, 1)), substring(metric, 2)) else metric))
}

# Fit labels are written for the middle of a sentence. A table needs a capital.
capital_runs <- function(x) {
  if (grepl("^[a-z]", x[[1]]$t)) x[[1]]$t <- sentence_case(x[[1]]$t)
  x
}

ms_fit_runs <- function(fit, style, digits) {
  if (is.null(fit) || !nrow(fit)) return(NULL)
  # The note already gives the number of rows.
  fit <- fit[fit$Metric != "Rows used", , drop = FALSE]
  pieces <- lapply(seq_len(nrow(fit)), function(n) {
    metric <- as.character(fit$Metric[n]); value <- fit$Value[n]
    if (!is.finite(value)) return(NULL)
    if (grepl("( p|^p)$", metric)) return(runs(ms_fit_label(sub(" ?p$", "", metric)), " ", ms_p_text(value, style)))
    runs(ms_fit_label(metric), " = ", ms_fit_value(metric, value, style, digits))
  })
  join_runs(Filter(length, pieces))
}

ms_fit_body <- function(fit, style, digits) {
  fit <- fit[is.finite(fit$Value), , drop = FALSE]
  label <- function(metric) capital_runs(ms_fit_label(metric))
  list(headers = list(run("Measure"), run("Value")),
       cells = list(lapply(as.character(fit$Metric), label),
                    lapply(seq_len(nrow(fit)), function(n) ms_fit_value(as.character(fit$Metric[n]), fit$Value[n], style, digits))),
       numeric = c(FALSE, TRUE), rows = nrow(fit))
}

# A one-row test and its one-row estimate are two halves of one finding, so
# they share a table. Longer tables stay apart.
manuscript_tables <- function(result, style, digits = 2) {
  method <- result$method
  if (method == "table_one") return(list(ms_table_one(result, style, digits)))
  subject <- ms_subject(result)
  about <- function(text) if (is.null(subject)) text else paste(text, "for", subject)
  name <- ms_method_title(result)
  keep <- ms_data_names(result)
  size_note <- ms_size_note(result, style)
  specs <- list()
  add <- function(title, data, note = NULL, literal = FALSE) {
    if (is.data.frame(data) && nrow(data) && ncol(data)) {
      specs[[length(specs) + 1L]] <<- list(title = title, data = data, note = note, literal = literal)
    }
  }
  estimates <- result$estimates; tests <- result$tests; fit <- result$fit
  extra <- supplementary_tables(result)
  # The descriptive table comes first, as it would in print.
  add(about("Descriptive statistics"), extra[["Group summaries"]], size_note)
  # The first heading of a grid names its rows, so the note names its columns.
  across <- result$extras$column %||% result$extras$after %||% result$extras$rater_2
  add(about("Observed counts"), extra[["Observed counts"]], runs(size_note, if (length(across) == 1L) sprintf(" Columns show %s.", across)), literal = TRUE)

  # One finding gets one table. These two engines report the same statistic in
  # both of their tables, so the halves are joined before anything is laid out.
  if (method == "repeated_anova" && !is.null(estimates) && !is.null(tests)) {
    tests$Partial_eta_squared <- estimates$Estimate[1]
    estimates <- NULL
  }
  if (method == "manova") tests <- NULL

  bayes <- if (!is.null(result$evidence) && nrow(result$evidence) == 1L && method != "correlation") result$evidence$Value[1]
  bayes_note <- if (!is.null(bayes)) runs(" ", BF_SYMBOL(), " used the default prior (", sub("^Fixed", "fixed", result$evidence$Prior[1]), ").")
  single <- !is.null(estimates) && nrow(estimates) == 1L && !is.null(tests) && nrow(tests) == 1L
  if (single) {
    merged <- cbind(estimates, tests[, setdiff(names(tests), c("Test", names(estimates))), drop = FALSE])
    if (method == "chi_square") merged$Effect <- NULL
    if (!is.null(bayes)) merged$BF10 <- bayes
    add(about(name), merged, runs(size_note, bayes_note))
  } else {
    if (!is.null(estimates)) {
      in_note <- method %in% REGRESSION_TABLES
      fitted <- if (in_note) ms_fit_runs(fit, style, digits)
      scale_note <- if (method %in% RATIO_METHODS) runs(" ", it("SE"), " is on the log scale.")
      title <- unname(ESTIMATE_TITLES[method])
      title <- if (is.na(title)) about(paste(name, "estimates")) else about(title)
      lead <- intersect(c("Term", "Variable", "Item"), names(estimates))
      if (method %in% c("multinomial_regression", "elastic_net_classification", "frequencies")) lead <- character(0)
      add(title, estimates[, c(lead, setdiff(names(estimates), lead)), drop = FALSE],
          runs(size_note, scale_note, if (length(fitted)) runs(" Fit: ", fitted, ".")),
          literal = method %in% c("classification_tree", "nearest_neighbors"))
      if (in_note) fit <- NULL
    }
    if (!is.null(tests)) {
      if (nrow(tests) == 1L && !is.null(bayes)) tests$BF10 <- bayes else bayes_note <- NULL
      title <- if (method == "naive_bayes") "Observed and predicted categories"
        else if (grepl("(test|ANOVA)$", name)) name else paste(name, "tests")
      add(about(title), tests, runs(size_note, bayes_note), literal = method == "naive_bayes")
    }
  }
  if (!is.null(fit) && any(is.finite(fit$Value))) {
    predictive <- any(fit$Metric %in% c("Accuracy", "RMSE"))
    add(about(if (predictive) "Performance on held-out rows" else "Model fit"), fit)
    specs[[length(specs)]]$fit <- TRUE
  }
  for (title in setdiff(names(extra), c("Group summaries", "Observed counts"))) {
    add(about(title), extra[[title]], literal = title == "Cluster centers")
  }
  lapply(specs, function(spec) {
    body <- if (isTRUE(spec$fit)) ms_fit_body(spec$data, style, digits)
      else ms_table_body(spec$data, result, style, digits, spec$literal)
    shown <- if (spec$literal) character(0) else ms_abbreviations(body, method)
    c(list(type = "table", title = spec$title, keep = keep, note = ms_note(spec$note, shown, style)), body)
  })
}

# Results in sentences -----------------------------------------------------

# The statistic, its degrees of freedom, and its p-value, in the order the
# manual sets.
ms_test_runs <- function(result, style, row = 1L, digits = 2) {
  tests <- result$tests
  if (is.null(tests) || nrow(tests) < row) return(NULL)
  test <- tests[row, , drop = FALSE]
  if (!"p" %in% names(test)) return(NULL)
  symbol <- ms_statistic_symbol(result$method)
  statistic <- NULL
  if (!is.null(symbol) && "Statistic" %in% names(test) && is.finite(test$Statistic)) {
    degrees <- unlist(test[intersect(c("df", "df1", "df2"), names(test))])
    degrees <- degrees[is.finite(degrees)]
    inside <- lapply(degrees, ms_df, style = style)
    # APA reports the sample size beside the degrees of freedom of a chi-square.
    if (identical(unname(STATISTIC_SYMBOLS[result$method]), "chi") && style$id != "ama" && length(inside)) {
      inside <- c(inside, list(runs(it("N"), " = ", ms_count(ms_cases(result) %||% result$n_used, style))))
    }
    placed <- if (!length(inside)) NULL
      else if (style$id == "ama") lapply(join_runs(inside, ","), function(r) { r$v <- "sub"; r })
      else runs("(", join_runs(inside), ")")
    statistic <- runs(symbol, placed, " = ", ms_number(test$Statistic, style, digits))
  }
  join_runs(Filter(length, list(statistic, ms_p_text(test$p, style))))
}

# The estimate with its interval. A sentence carries one estimate, so a model
# with many coefficients sends the reader to the table instead.
ms_estimate_runs <- function(result, style, digits = 2) {
  row <- result$estimates
  if (is.null(row) || nrow(row) != 1L) return(NULL)
  pieces <- list()
  if ("Estimate" %in% names(row) && is.finite(row$Estimate)) {
    bounded <- result$method %in% c("partial_correlation", "agreement", "chi_square", "repeated_anova")
    symbol <- ms_estimate_symbol(result$method) %||%
      run(switch(result$method, one_sample_t = "mean difference", independent_t = , equivalence = , paired_t = "mean difference",
                 mann_whitney = , paired_wilcoxon = "location shift", two_proportions = "difference in proportions",
                 meta_analysis = "pooled effect", "estimate"))
    pieces <- c(pieces, list(runs(symbol, " = ", ms_number(row$Estimate, style, digits, bounded))))
    if (all(c("Lower", "Upper") %in% names(row)) && is.finite(row$Lower) && is.finite(row$Upper)) {
      pieces <- c(pieces, list(runs(sprintf("%s%% CI%s ", interval_width(result), if (style$id == "ama") "," else ""),
                                    ms_interval(row$Lower, row$Upper, style, digits, bounded))))
    }
  }
  if ("Proportion" %in% names(row)) {
    pieces <- c(pieces, list(runs("proportion = ", ms_number(row$Proportion, style, digits, TRUE)),
                             runs(sprintf("%s%% CI%s ", interval_width(result), if (style$id == "ama") "," else ""),
                                  ms_interval(row$Lower, row$Upper, style, digits, TRUE))))
  }
  if ("Omega_squared" %in% names(row)) {
    pieces <- c(pieces, list(runs(COLUMN_LABELS$Omega_squared, " = ", ms_number(row$Omega_squared, style, digits, TRUE))))
  }
  if (is.numeric(row$Effect) && is.finite(row$Effect)) {
    pieces <- c(pieces, list(runs(ms_effect_symbol(row$Effect_name), " = ", ms_number(row$Effect, style, digits))))
  }
  if (!length(pieces)) NULL else join_runs(pieces)
}

# Models that test several terms report each one in turn.
ms_term_tests <- function(result, style, digits = 2) {
  rows <- result$estimates
  if (!result$method %in% c("factorial_anova", "manova") || is.null(rows)) return(NULL)
  value <- if (result$method == "manova") rows$Approx_F else rows$Statistic
  shown <- which(is.finite(value) & is.finite(rows$p))
  if (!length(shown) || length(shown) > 6L) return(NULL)
  residual <- rows$df[trimws(rows$Term) == "Residuals"]
  told <- lapply(shown, function(n) {
    degrees <- if (result$method == "manova") c(rows$Num_df[n], rows$Den_df[n]) else c(rows$df[n], residual)
    inside <- join_runs(lapply(degrees, ms_df, style = style), if (style$id == "ama") "," else ", ")
    placed <- if (style$id == "ama") lapply(inside, function(r) { r$v <- "sub"; r }) else runs("(", inside, ")")
    runs(gsub(":", " \u00d7 ", trimws(rows$Term[n]), fixed = TRUE), ", ", it("F"), placed, " = ", ms_number(value[n], style, digits), ", ", ms_p_text(rows$p[n], style),
         if (!is.null(rows$Partial_eta_squared)) runs(", partial ", it("\u03b7"), SQUARED, " = ", ms_number(rows$Partial_eta_squared[n], style, digits, TRUE)))
  })
  join_runs(told, "; ")
}

# Every manual expects the text to send the reader to each table and figure.
ms_callout <- function(style, first_table, tables, figure) {
  spell <- function(n) if (style$id == "ieee") as.character(utils::as.roman(n)) else as.character(n)
  word <- if (style$id == "mla") c("table", "tables", "fig.") else if (style$id == "ieee") c("Table", "Tables", "Fig.") else c("Table", "Tables", "Figure")
  parts <- c(
    if (tables == 1L) paste(word[1], spell(first_table)),
    if (tables > 1L) paste(word[2], spell(first_table), if (tables == 2L) "and" else "to", spell(first_table + tables - 1L)),
    if (!is.null(figure)) paste(word[3], figure))
  if (!length(parts)) return(NULL)
  joined <- if (tables == 2L && length(parts) == 2L) paste(parts, collapse = ", and ") else paste(parts, collapse = " and ")
  runs("The details are in ", joined, ".")
}

# The paragraph states what was run, on how many rows, and what came out. It
# makes no claim about importance, which is the author's to argue.
# What a reader of the paper has to know about the estimation itself.
design_sentence <- function(result) {
  e <- result$extras
  if (result$method %in% c("survey_means", "survey_linear", "survey_logistic")) {
    parts <- c(sprintf("weighted by %s", e$weights), if (nzchar(e$strata)) sprintf("stratified by %s", e$strata), if (nzchar(e$psu)) sprintf("clustered by %s", e$psu))
    return(sprintf("Estimates were %s, using the survey package for R.", join_words(parts)))
  }
  if (result$method %in% c("pooled_linear", "pooled_logistic")) {
    return(sprintf("Missing values were imputed %d times with chained equations in the mice package for R%s, and the estimates were combined with Rubin's rules.", e$copies,
                   if (length(e$auxiliary)) sprintf(", with help from %s", join_words(e$auxiliary)) else ""))
  }
  NULL
}

manuscript_text <- function(result, style, digits = 2, cite = NULL, callout = NULL, first = TRUE) {
  subject <- ms_subject(result)
  extras <- result$extras
  by <- extras$group %||% extras$within
  opening <- paste0("Daybreak ", DAYBREAK_VERSION, " and R ", as.character(getRversion()))
  what <- ms_method_phrase(result)
  if (!is.null(subject)) what <- paste(what, "for", subject)
  if (length(by) == 1L && nzchar(by) && !is.null(subject)) what <- paste(what, "by", by)
  rows <- runs(" The analysis used ", ms_count(result$n_used, style), if (result$n_used == 1L) " row" else " rows",
               if (isTRUE(result$n_omitted > 0)) runs(", and ", ms_count(result$n_omitted, style),
                                                     " more were left out because a required value was missing"), ".")
  # AMA places its citation after the period, and the others place it beside
  # the software it belongs to.
  extra <- c(preparation_sentence(result), design_sentence(result))
  if (length(extra)) rows <- runs(rows, " ", paste(extra, collapse = " "))
  # In a longer document the software is named once, at the first analysis.
  first <- if (!isTRUE(first)) runs(sprintf("The next analysis was %s.", what), rows)
    else if (style$id == "ama") runs(opening, " were used to run ", what, ".", cite, rows)
    else runs(opening, cite, " were used to run ", what, ".", rows)
  paragraphs <- list(first)
  groups <- group_summary_table(result)
  second <- NULL
  if (!is.null(groups) && nrow(groups) <= 6L) {
    told <- lapply(seq_len(nrow(groups)), function(n) {
      runs(as.character(groups[[1]][n]), " (", it("M"), " = ", ms_number(groups$Mean[n], style, digits), ", ",
           it("SD"), " = ", ms_number(groups$SD[n], style, digits), ", ", it("n"), " = ", ms_count(groups$N[n], style), ")")
    })
    last <- told[[length(told)]]
    second <- runs("The groups were ", join_runs(told[-length(told)]), if (length(told) > 2L) "," , " and ", last, ".")
    if (result$method %in% c("paired_t", "paired_wilcoxon")) second[[1]]$t <- "The measures were "
    if (result$method %in% c("repeated_anova", "friedman")) second[[1]]$t <- "The conditions were "
  }
  tested <- ms_test_runs(result, style, 1L, digits)
  # The first equivalence row is a summary of the two one-sided tests, and it
  # has a p-value but no statistic of its own.
  if (result$method == "equivalence" && length(tested)) tested <- runs("larger one-sided ", tested)
  found <- join_runs(Filter(length, list(if (!result$method %in% c("manova", "meta_analysis")) tested, ms_estimate_runs(result, style, digits),
    if (!is.null(result$evidence) && nrow(result$evidence) == 1L && result$method != "correlation") {
      value <- ms_bf(result$evidence$Value[1], style)
      runs(BF_SYMBOL(), if (grepl("^[<>]", runs_plain(value))) " " else " = ", value)
    })))
  if (!length(found)) found <- ms_term_tests(result, style, digits)
  if (length(found)) second <- runs(second, if (length(second)) " ", "The result was ", found, ".")
  if (length(callout)) second <- runs(second, if (length(second)) " ", callout)
  if (length(second)) paragraphs <- c(paragraphs, list(second))
  lapply(paragraphs, bind_values)
}

# Software references. R asks to be cited, and so does this app through its
# CITATION.cff. Both entries are written out for each manual.
manuscript_references <- function(style) {
  r_year <- R.version$year
  r_version <- as.character(getRversion())
  year <- substr(DAYBREAK_RELEASE_DATE, 1, 4)
  r_title <- it("R: A language and environment for statistical computing")
  r_title_caps <- it("R: A Language and Environment for Statistical Computing")
  r_url <- "https://www.R-project.org/"
  url <- "https://github.com/drabhikroy/daybreak"
  today <- paste(month.name[as.integer(format(Sys.Date(), "%m"))], as.integer(format(Sys.Date(), "%d")), format(Sys.Date(), "%Y"))
  today <- sub("^(\\S+ \\d+) ", "\\1, ", today)
  switch(style$id,
    apa = list(
      runs("R Core Team. (", r_year, "). ", r_title, " (Version ", r_version, ") [Computer software]. R Foundation for Statistical Computing. ", r_url),
      runs("Roy, A. (", year, "). ", it("Daybreak"), " (Version ", DAYBREAK_VERSION, ") [Computer software]. ", url)),
    mla = list(
      runs("R Core Team. ", r_title_caps, ". Version ", r_version, ", R Foundation for Statistical Computing, ", r_year, ", www.R-project.org."),
      runs("Roy, Abhik. ", it("Daybreak"), ". Version ", DAYBREAK_VERSION, ", ", year, ", github.com/drabhikroy/daybreak.")),
    chicago = list(
      runs("R Core Team. ", r_year, ". ", r_title_caps, ". V. ", r_version, ". R Foundation for Statistical Computing. ", r_url, "."),
      runs("Roy, Abhik. ", year, ". ", it("Daybreak"), ". V. ", DAYBREAK_VERSION, ". ", url, ".")),
    ama = list(
      runs("1. Roy A. ", it("Daybreak"), ". Version ", DAYBREAK_VERSION, ". ", year, ". Accessed ", today, ". ", url),
      runs("2. R Core Team. ", r_title_caps, ". Version ", r_version, ". R Foundation for Statistical Computing; ", r_year, ". Accessed ", today, ". ", r_url)),
    ieee = list(
      runs("[1] A. Roy, ", it("Daybreak"), ", ver. ", DAYBREAK_VERSION, ", ", year, ". [Online]. Available: ", url),
      runs("[2] R Core Team, ", r_title_caps, ", ver. ", r_version, ". Vienna, Austria: R Foundation for Statistical Computing, ", r_year, ". [Online]. Available: ", r_url))
  )
}

# The in-text form has to match the reference list below it: names and years
# for some manuals, and numbers in order of appearance for the others.
manuscript_citation <- function(style) {
  r_year <- R.version$year
  year <- substr(DAYBREAK_RELEASE_DATE, 1, 4)
  switch(style$id,
    apa = run(sprintf(" (R Core Team, %s; Roy, %s)", r_year, year)),
    mla = run(" (R Core Team; Roy)"),
    chicago = run(sprintf(" (R Core Team %s; Roy %s)", r_year, year)),
    ama = run("1,2", v = "sup"),
    ieee = run(" [1], [2]"))
}

# The figure loses its on-screen title and subtitle, because the caption takes
# over that job, and sits on white with dark text.
manuscript_plot <- function(result, palette = "standard", grayscale = FALSE) {
  plot <- analysis_plot(result, "light", if (isTRUE(grayscale)) "monochrome" else palette)
  title <- plot$labels$title %||% method_name(result$method)
  blank <- ggplot2::element_rect(fill = "white", color = NA)
  plot <- plot + ggplot2::labs(title = NULL, subtitle = NULL) + ggplot2::theme(
    plot.background = blank, panel.background = blank, legend.background = blank, legend.key = blank, strip.background = blank,
    text = ggplot2::element_text(color = "black"),
    axis.text.x = ggplot2::element_text(color = "black"), axis.text.y = ggplot2::element_text(color = "black"),
    panel.grid.major = ggplot2::element_line(color = "gray90", linewidth = 0.3),
    axis.title.x = ggplot2::element_text(color = "black", face = "plain", margin = ggplot2::margin(t = 10)),
    axis.title.y = ggplot2::element_text(color = "black", face = "plain", margin = ggplot2::margin(r = 10)),
    plot.margin = ggplot2::margin(6, 8, 6, 6)
  )
  list(plot = plot, title = title)
}

# Numbering ------------------------------------------------------------------
ms_counting <- function(x) {
  # A cleared number box arrives as NA. Counting starts at one in that case.
  x <- suppressWarnings(as.integer(x))
  if (length(x) != 1L || is.na(x) || x < 1L) 1L else min(x, 3999L)
}

ms_author <- function(author) trimws(substr(paste(author, collapse = " "), 1, 60))

ms_heading <- function(text, style, side = NULL, bold = !style$heading_upper) {
  list(type = "heading", runs = run(if (style$heading_upper) toupper(text) else text, b = bold), side = side)
}

# Second-level headings, set the way each manual sets them.
ms_subheading <- function(text, style, keep = character(0)) {
  text <- ms_title(text, style, unlist(keep))
  list(type = "subheading", runs = switch(style$id, ieee = it(text), mla = it(text), run(text, b = TRUE)), side = "left")
}

number_table <- function(table, number, style) {
  table$number <- number
  table$caption <- ms_caption("table", number, table$title, style, table$keep)
  table
}

manuscript_reference_blocks <- function(style) {
  c(list(ms_heading(style$references, style, if (style$id == "mla") "center", !style$heading_upper && style$id != "mla")),
    lapply(manuscript_references(style), function(entry) list(type = "reference", runs = entry)))
}

# The paragraphs, tables, and figure of one result, numbered from the given
# starting points. A single export and a collection are both built from this.
manuscript_blocks <- function(result, style, contents, digits, first_table, first_figure, palette, grayscale, first = TRUE) {
  tables <- if (contents %in% c("all", "tables")) manuscript_tables(result, style, digits) else list()
  blocks <- list()
  if (contents %in% c("all", "text")) {
    callout <- if (contents == "all") ms_callout(style, first_table, length(tables), first_figure)
    blocks <- lapply(manuscript_text(result, style, digits, manuscript_citation(style), callout, first), function(p) list(type = "paragraph", runs = p))
  }
  blocks <- c(blocks, lapply(seq_along(tables), function(n) number_table(tables[[n]], first_table + n - 1L, style)))
  if (contents %in% c("all", "figure")) {
    figure <- manuscript_plot(result, palette, grayscale)
    blocks <- c(blocks, list(list(type = "figure", plot = figure$plot, number = first_figure, title = figure$title, width = 6.5, height = 4.2,
                                  caption = ms_caption("figure", first_figure, figure$title, style, ms_data_names(result)),
                                  alt = sprintf("%s. %s.", method_name(result$method), figure$title))))
  }
  blocks
}

# The single entry point for one result. Everything a file will contain is
# settled here, so the preview and all nine file types start from the same list.
build_manuscript <- function(result, style = "apa", contents = "all", digits = 2, first_table = 1, first_figure = 1,
                             author = "", palette = "standard", grayscale = FALSE) {
  style <- manuscript_style(style)
  digits <- if (length(digits) == 1L && digits %in% 2:3) as.integer(digits) else 2L
  if (!contents %in% MANUSCRIPT_CONTENTS) contents <- "all"
  with_text <- contents %in% c("all", "text")
  blocks <- c(if (with_text) list(ms_heading("Results", style)),
              manuscript_blocks(result, style, contents, digits, ms_counting(first_table), ms_counting(first_figure), palette, grayscale),
              if (with_text) manuscript_reference_blocks(style))
  list(style = style, blocks = blocks, author = ms_author(author), method = result$method, title = paste(method_name(result$method), "results"))
}
