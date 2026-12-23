# Table 1, survey weights, and pooled imputation -----------------------------
#
# These methods share one concern: the rows in a file do not always stand for
# themselves. A weighted row speaks for many people, a filled-in value is a
# guess with a spread of its own, and a table of characteristics shows whether
# two groups were alike to begin with. Each engine returns the same record as
# every other method, so the writing, the figures, and the exports need no
# special route.

# Characteristics by group ---------------------------------------------------

# The size of a gap between two groups in standard deviation units. It is used
# here in place of a p-value because the question a Table 1 answers is how
# different the groups are, and a p-value mostly answers how many rows there
# were. Categories use the Mahalanobis form of Yang and Dalton (2012), which
# for two categories is the familiar difference in proportions over its pooled
# spread.
standardized_difference <- function(x, group) {
  keep <- !is.na(x) & !is.na(group)
  x <- x[keep]; group <- droplevels(factor(group[keep]))
  if (nlevels(group) != 2L || any(table(group) < 2L)) return(NA_real_)
  if (is.numeric(x)) {
    means <- tapply(x, group, mean); spreads <- tapply(x, group, stats::var)
    pooled <- sqrt(mean(spreads))
    if (!is.finite(pooled) || pooled <= sqrt(.Machine$double.eps)) return(NA_real_)
    return(abs(unname(means[1] - means[2])) / pooled)
  }
  shares <- prop.table(table(droplevels(factor(x)), group), 2)
  if (nrow(shares) < 2L) return(0)
  first <- shares[-1, 1]; second <- shares[-1, 2]
  spread <- function(p) diag(p, length(p)) - tcrossprod(p)
  pooled <- (spread(first) + spread(second)) / 2
  gap <- first - second
  solved <- tryCatch(solve(pooled, gap), error = function(e) NULL)
  if (is.null(solved)) return(NA_real_)
  sqrt(max(0, sum(gap * solved)))
}

analyze_table_one <- function(data, roles, options) {
  variables <- roles$variables
  group <- roles$group %||% ""
  group <- if (length(group) == 1L && nzchar(group)) group else ""
  require_columns(data, c(variables, if (nzchar(group)) group))
  omitted <- 0L
  if (nzchar(group)) {
    omitted <- sum(is.na(data[[group]]))
    data <- data[!is.na(data[[group]]), , drop = FALSE]
    data[[group]] <- droplevels(factor(data[[group]]))
    need_levels(data[[group]], 2, 8, "The group column")
  }
  need_n(nrow(data), 2, "rows")
  sets <- list(Total = rep(TRUE, nrow(data)))
  if (nzchar(group)) for (g in levels(data[[group]])) sets[[g]] <- data[[group]] == g
  # A category called Total would take the name of the overall column.
  if (anyDuplicated(names(sets))) stop("One group is called Total, which is the name of the overall column. Rename that category first.")
  long <- list(); gaps <- list()
  for (v in variables) {
    x <- data[[v]]
    if (all(is.na(x))) stop(sprintf("%s has no observed values.", column_label(v)))
    numeric <- is.numeric(x)
    if (!numeric) {
      x <- droplevels(factor(x))
      if (nlevels(x) > 30L) stop(sprintf("%s has %d different entries, which is too many to list. Choose a column with fewer categories.", column_label(v), nlevels(x)))
    }
    if (length(sets) == 3L) gaps[[v]] <- standardized_difference(x, data[[group]])
    for (s in names(sets)) {
      z <- x[sets[[s]]]; seen <- z[!is.na(z)]
      base <- data.frame(Variable = v, Level = NA_character_, Set = s, Kind = if (numeric) "numeric" else "category",
                         N = length(seen), Missing = sum(is.na(z)), Mean = NA_real_, SD = NA_real_, Median = NA_real_,
                         Q1 = NA_real_, Q3 = NA_real_, Count = NA_real_, Percent = NA_real_, stringsAsFactors = FALSE)
      if (numeric) {
        if (length(seen)) {
          base$Mean <- mean(seen); base$SD <- if (length(seen) > 1L) stats::sd(seen) else NA_real_
          base$Median <- stats::median(seen)
          base[c("Q1", "Q3")] <- as.list(unname(stats::quantile(seen, c(0.25, 0.75))))
        }
      } else {
        counts <- table(seen)
        base <- base[rep(1L, length(counts)), ]
        base$Level <- names(counts); base$Count <- as.numeric(counts)
        base$Percent <- if (length(seen)) as.numeric(counts) / length(seen) else NA_real_
      }
      long[[length(long) + 1L]] <- base
    }
  }
  long <- do.call(rbind, long); rownames(long) <- NULL
  spread <- if (identical(options$table_one_center, "median")) "median" else "mean"
  sizes <- vapply(sets, sum, integer(1))
  shown <- table_one_text(long, names(sets), sizes, spread, gaps)
  gap_values <- unlist(gaps)
  checks <- if (length(gap_values) && any(is.finite(gap_values))) {
    large <- names(gap_values)[is.finite(gap_values) & gap_values >= 0.1]
    check_row("Balance between groups", if (length(large)) sprintf("%d of %d at or above 0.10", length(large), length(gap_values)) else "All below 0.10",
              if (length(large)) sprintf("These characteristics differ by a tenth of a standard deviation or more: %s.", paste(large, collapse = ", "))
              else "A tenth of a standard deviation is a common line for a gap worth noticing.", if (length(large)) "warn" else "ok")
  } else check_row("Balance between groups", "Not measured", "A standardized difference compares exactly two groups.", "note")
  blank <- vapply(variables, function(v) sum(is.na(data[[v]])), integer(1))
  checks <- rbind(checks, check_row("Missing entries", if (any(blank > 0)) sprintf("%d columns", sum(blank > 0)) else "None",
                                    if (any(blank > 0)) sprintf("Percentages leave blank entries out. The columns with blanks are %s.", paste(variables[blank > 0], collapse = ", "))
                                    else "Every selected column is complete.", if (any(blank > 0)) "note" else "ok"))
  quoted <- paste(r_str(variables), collapse = ", ")
  code <- c(sprintf("characteristics <- c(%s)", quoted),
            if (nzchar(group)) sprintf("groups <- factor(df[[%s]])", r_str(group)) else "groups <- factor(rep(\"Total\", nrow(df)))",
            "for (v in characteristics) {",
            "  cat(\"\\n\", v, \"\\n\")",
            "  if (is.numeric(df[[v]])) {",
            "    print(aggregate(df[[v]], list(group = groups), function(x) c(mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE), median = median(x, na.rm = TRUE))))",
            "  } else {",
            "    counts <- table(df[[v]], groups)",
            "    print(counts)",
            "    print(round(100 * prop.table(counts, 2), 1))",
            "  }",
            "}")
  result_record("table_one", nrow(data), omitted, estimates = shown, checks = checks, plot_kind = "table_one", plot_data = long,
                extras = list(variables = variables, group = group, table_one = long, sets = names(sets), sizes = sizes, center = spread, gaps = gaps),
                code = code)
}

# The wide version for the screen. The export formats the same long table by
# its own rules, so neither one is parsed back out of text.
table_one_text <- function(long, sets, sizes, center, gaps) {
  rows <- unique(long[c("Variable", "Level")])
  out <- data.frame(Characteristic = ifelse(is.na(rows$Level), rows$Variable, paste(rows$Variable, rows$Level, sep = ": ")), stringsAsFactors = FALSE)
  for (s in sets) {
    part <- long[long$Set == s, ]
    at <- match(paste(rows$Variable, rows$Level), paste(part$Variable, part$Level))
    out[[sprintf("%s (n = %s)", s, format(sizes[[s]], big.mark = ","))]] <- vapply(at, function(i) {
      if (is.na(i)) return("0 (0.0%)")
      r <- part[i, ]
      if (r$Kind == "category") return(sprintf("%s (%s)", format(r$Count, big.mark = ","), fmt_pct(r$Percent)))
      if (center == "median") sprintf("%s (%s to %s)", fmt_num(r$Median), fmt_num(r$Q1), fmt_num(r$Q3))
      else sprintf("%s (SD %s)", fmt_num(r$Mean), fmt_num(r$SD))
    }, character(1))
  }
  if (length(gaps)) {
    first <- !duplicated(rows$Variable)
    out$Standardized_difference <- ifelse(first, unlist(gaps)[rows$Variable], NA_real_)
  }
  out
}

# Survey weights -------------------------------------------------------------
#
# The survey package does the estimation. What happens here is the part that is
# easy to get wrong by hand: rows with a missing answer are set aside inside
# the design and not deleted before it is built, because deleting them first
# makes the sampling design look smaller than it was and the intervals too
# narrow.

one_column <- function(x) if (length(x) == 1L && !is.na(x) && nzchar(x)) x else ""

survey_design <- function(data, roles) {
  if (!requireNamespace("survey", quietly = TRUE)) stop("Survey weights need the survey package. Run install.packages(\"survey\") and restart Daybreak.")
  weight <- roles$weights; strata <- one_column(roles$strata %||% ""); psu <- one_column(roles$psu %||% "")
  need_numeric(data, weight)
  design_columns <- c(weight, if (nzchar(strata)) strata, if (nzchar(psu)) psu)
  w <- data[[weight]]
  if (any(w < 0, na.rm = TRUE)) stop(sprintf("%s holds negative values. A survey weight has to be zero or more.", column_label(weight)))
  usable <- stats::complete.cases(data[design_columns]) & !is.na(w) & w > 0
  if (sum(usable) < 5L) stop("Fewer than five rows have a usable weight.")
  frame <- data[usable, , drop = FALSE]
  if (nzchar(strata)) frame[[strata]] <- droplevels(factor(frame[[strata]]))
  one_sided <- function(name) stats::as.formula(paste("~", bt(name)))
  design <- survey::svydesign(ids = if (nzchar(psu)) one_sided(psu) else ~1, strata = if (nzchar(strata)) one_sided(strata),
                              weights = one_sided(weight), data = frame, nest = TRUE)
  code <- c("library(survey)",
            "# A stratum with one sampled unit borrows its spread from the whole sample.",
            "options(survey.lonely.psu = \"adjust\")",
            sprintf("df <- df[complete.cases(df[c(%s)]) & df[[%s]] > 0, ]", paste(r_str(design_columns), collapse = ", "), r_str(weight)),
            sprintf("design <- svydesign(ids = ~%s, strata = %s, weights = ~%s, data = df, nest = TRUE)",
                    if (nzchar(psu)) bt(psu) else "1", if (nzchar(strata)) paste0("~", bt(strata)) else "NULL", bt(weight)))
  list(design = design, unusable = sum(!usable), weight = weight, strata = strata, psu = psu, code = code)
}

with_survey_options <- function(code) {
  old <- options(survey.lonely.psu = "adjust")
  on.exit(options(old), add = TRUE)
  force(code)
}

# Kish's effective sample size: how many equally weighted rows would carry the
# same information as these unequally weighted ones.
effective_rows <- function(w) sum(w)^2 / sum(w^2)

survey_checks <- function(built, used) {
  w <- stats::weights(used)
  effective <- effective_rows(w); kept <- effective / length(w)
  ratio <- max(w) / min(w)
  degrees <- survey::degf(used)
  rbind(
    check_row("Weight variation", sprintf("Worth about %s equally weighted rows", format(round(effective), big.mark = ",")),
              sprintf("The %s rows carry the information of %s%% as many equally weighted ones. The largest weight is %s times the smallest.",
                      format(length(w), big.mark = ","), fmt_num(100 * kept, 0), fmt_num(ratio, 1)), if (kept >= 0.5) "ok" else "warn"),
    check_row("Sampling units", if (degrees >= 20) "Enough to judge uncertainty" else "Few",
              sprintf("The design leaves %s degrees of freedom. Below about 20, the intervals themselves are rough.", format(degrees)), if (degrees >= 20) "ok" else "warn"),
    if (built$unusable > 0) check_row("Rows without a usable weight", format(built$unusable, big.mark = ","),
                                      "Rows with a blank or zero weight, or a blank stratum or cluster, cannot stand for anyone and were left out.", "note")
  )
}

survey_fit <- function(used, extra = NULL) {
  w <- stats::weights(used)
  rbind(extra, data.frame(Metric = c("Rows used", "Effective rows", "Design degrees of freedom"),
                          Value = c(length(w), effective_rows(w), survey::degf(used))))
}

analyze_survey_means <- function(data, roles, options) {
  variables <- roles$variables; group <- one_column(roles$group %||% ""); level <- confidence_level(options)
  require_columns(data, c(variables, roles$weights))
  built <- survey_design(data, roles)
  design <- built$design
  frame <- design$variables
  sets <- list("All rows" = rep(TRUE, nrow(frame)))
  if (nzchar(group)) {
    g <- droplevels(factor(frame[[group]])); need_levels(g, 2, 12, "The group column")
    sets <- stats::setNames(lapply(levels(g), function(k) !is.na(g) & g == k), levels(g))
  }
  rows <- list()
  with_survey_options(for (v in variables) {
    x <- frame[[v]]
    numeric <- is.numeric(x)
    levels_here <- if (numeric) NA_character_ else levels(droplevels(factor(x)))
    if (!numeric && length(levels_here) > 30L) stop(sprintf("%s has %d different entries, which is too many to list.", column_label(v), length(levels_here)))
    for (s in names(sets)) for (k in levels_here) {
      # Working columns with fixed names avoid any clash with a reader's own.
      target <- stats::update(design, .daybreak_value = if (numeric) x else as.numeric(as.character(x) == k))
      part <- subset(target, sets[[s]] & !is.na(x))
      n <- nrow(part$variables)
      if (n < 2L) next
      degrees <- max(1, survey::degf(part))
      estimate <- survey::svymean(~.daybreak_value, part)
      value <- as.numeric(stats::coef(estimate)); error <- as.numeric(survey::SE(estimate))
      bounds <- if (numeric) value + c(-1, 1) * stats::qt(1 - (1 - level) / 2, degrees) * error
        # A share near 0 or 1 needs an interval that respects those ends.
        else if (value <= 0 || value >= 1) c(NA_real_, NA_real_)
        else as.numeric(attr(survey::svyciprop(~.daybreak_value, part, method = "logit", level = level, df = degrees), "ci"))
      rows[[length(rows) + 1L]] <- data.frame(Variable = v, Category = k, Group = s, Measure = if (numeric) "Mean" else "Share",
                                              Estimate = value, Std_error = error, Lower = bounds[1], Upper = bounds[2],
                                              Unweighted = mean(part$variables$.daybreak_value), N = n, stringsAsFactors = FALSE)
    }
  })
  estimates <- do.call(rbind, rows)
  if (is.null(estimates)) stop("No selected column had two or more usable rows.")
  if (all(is.na(estimates$Category))) estimates$Category <- NULL
  used <- with_survey_options(subset(design, stats::complete.cases(frame[variables])))
  calls <- unlist(lapply(variables, function(v) {
    term <- if (is.numeric(frame[[v]])) bt(v) else sprintf("factor(%s)", bt(v))
    if (nzchar(group)) sprintf("svyby(~%s, ~%s, design, svymean, na.rm = TRUE, vartype = c(\"se\", \"ci\"), level = %s)", term, bt(group), level)
    else sprintf("confint(svymean(~%s, design, na.rm = TRUE), level = %s, df = degf(design))", term, level)
  }))
  result_record("survey_means", nrow(frame), built$unusable, estimates = estimates, fit = survey_fit(design), checks = survey_checks(built, design),
                plot_kind = "survey_means", plot_data = estimates,
                extras = list(variables = variables, group = group, weights = built$weight, strata = built$strata, psu = built$psu),
                code = c(built$code, calls))
}

survey_model <- function(method, data, roles, options) {
  level <- confidence_level(options); logistic <- identical(method, "survey_logistic")
  require_columns(data, c(roles$outcome, roles$predictors, roles$weights))
  built <- survey_design(data, roles)
  frame <- built$design$variables
  complete <- stats::complete.cases(frame[c(roles$outcome, roles$predictors)])
  need_n(sum(complete), length(roles$predictors) + 5)
  outcome <- roles$outcome; event <- NULL
  if (logistic) {
    binary <- binary01(frame[[outcome]][complete]); event <- binary$event
    values <- rep(NA_real_, nrow(frame)); values[complete] <- binary$value
    built$design <- stats::update(built$design, .daybreak_outcome = values)
  } else need_numeric(frame, outcome)
  used <- subset(built$design, complete)
  used$variables[] <- lapply(used$variables, function(x) if (is.factor(x)) droplevels(x) else x)
  form <- formula_from(if (logistic) ".daybreak_outcome" else outcome, roles$predictors)
  need_model_matrix(form, used$variables, minimum_residual_df = 2L)
  model <- with_survey_options(survey::svyglm(form, design = used, family = if (logistic) stats::quasibinomial() else stats::gaussian()))
  if (any(!is.finite(stats::coef(model)))) stop("The weighted model could not estimate every coefficient. Remove redundant predictors or empty categories.")
  if (model$df.residual < 1) stop("The sampling design leaves no degrees of freedom for this many predictors. Remove predictors, or check the stratum and cluster columns.")
  table <- as.data.frame(with_survey_options(summary(model)$coefficients))
  critical <- stats::qt(1 - (1 - level) / 2, model$df.residual)
  coefs <- data.frame(Term = rownames(table), Estimate = table[[1]], Std_error = table[[2]], Statistic = table[[3]], p = table[[4]],
                      Lower = table[[1]] - critical * table[[2]], Upper = table[[1]] + critical * table[[2]], stringsAsFactors = FALSE)
  if (logistic) coefs[c("Estimate", "Lower", "Upper")] <- exp(coefs[c("Estimate", "Lower", "Upper")])
  # The unweighted model beside the weighted one shows what the weights did.
  plain <- if (logistic) stats::glm(form, data = used$variables, family = stats::binomial()) else stats::lm(form, data = used$variables)
  beside <- stats::coef(plain)[coefs$Term]
  extra <- NULL
  if (!logistic) {
    w <- stats::weights(used); y <- used$variables[[outcome]]
    extra <- data.frame(Metric = "R squared", Value = 1 - sum(w * stats::residuals(model, "response")^2) / sum(w * (y - stats::weighted.mean(y, w))^2))
  }
  fitted_line <- sprintf("fit <- svyglm(%s, design = subset(design, complete.cases(design$variables[c(%s)])), family = %s)",
                         formula_string(form), paste(r_str(c(outcome, roles$predictors)), collapse = ", "), if (logistic) "quasibinomial()" else "gaussian()")
  result_record(method, nrow(used$variables), nrow(data) - nrow(used$variables), coefs, fit = survey_fit(used, extra), checks = survey_checks(built, used),
                model = model, plot_kind = "coefficients", plot_data = coefs,
                extras = list(outcome = outcome, predictors = roles$predictors, event = event, weights = built$weight, strata = built$strata, psu = built$psu,
                              formula = formula_string(form),
                              unweighted = data.frame(Term = coefs$Term, Weighted = coefs$Estimate, Unweighted = unname(if (logistic) exp(beside) else beside), stringsAsFactors = FALSE)),
                code = c(if (logistic) c(built$code[-length(built$code)],
                                         sprintf("df$.daybreak_outcome <- as.integer(factor(df[[%s]])) - 1", r_str(outcome)), built$code[length(built$code)]) else built$code,
                         fitted_line, "summary(fit)",
                         sprintf(if (logistic) "exp(confint(fit, level = %s, ddf = fit$df.residual))" else "confint(fit, level = %s, ddf = fit$df.residual)", level)))
}

analyze_survey_linear <- function(data, roles, options) survey_model("survey_linear", data, roles, options)
analyze_survey_logistic <- function(data, roles, options) survey_model("survey_logistic", data, roles, options)

# Pooled imputation ----------------------------------------------------------
#
# Filling a blank once and analyzing the result as if it had been observed
# makes every interval too narrow. Here the blanks are filled many times, the
# model is fitted to each completed copy, and Rubin's rules combine the fits so
# that the disagreement among the copies widens the final interval.
pooled_model <- function(method, data, roles, options) {
  if (!requireNamespace("mice", quietly = TRUE)) stop("Pooled models need the mice package. Run install.packages(\"mice\") and restart Daybreak.")
  logistic <- identical(method, "pooled_logistic"); level <- confidence_level(options)
  outcome <- roles$outcome; helpers <- roles$auxiliary %||% character(0); helpers <- helpers[nzchar(helpers)]
  model_columns <- c(outcome, roles$predictors); columns <- c(model_columns, helpers)
  require_columns(data, columns)
  if (!logistic) need_numeric(data, outcome)
  frame <- data[columns]
  frame <- frame[rowSums(!is.na(frame[model_columns])) > 0, , drop = FALSE]
  if (!anyNA(frame[model_columns])) stop("The chosen columns have no missing values, so there is nothing to pool. Use the matching regression method instead.")
  empty <- columns[vapply(frame, function(x) all(is.na(x)), logical(1))]
  if (length(empty)) stop(sprintf("These columns have no observed values: %s.", paste(empty, collapse = ", ")))
  m <- as.integer(options$pool_copies %||% 20L); passes <- as.integer(options$pool_passes %||% 10L); seed <- as.integer(options$random_seed %||% 2026L)
  if (is.na(m) || m < 2L || m > 200L) stop("Choose between 2 and 200 completed copies.")
  if (is.na(passes) || passes < 1L || passes > 100L) stop("Choose between 1 and 100 passes.")
  if (is.na(seed) || seed < 0L) stop("The random seed must be a nonnegative whole number.")
  event <- NULL
  if (logistic) {
    f <- droplevels(factor(frame[[outcome]]))
    if (nlevels(f) != 2L) stop("The outcome must have exactly two observed values.")
    event <- levels(f)[2]; frame[[outcome]] <- f
  }
  complete <- stats::complete.cases(frame[model_columns])
  need_n(sum(complete), length(roles$predictors) + 5)
  form <- formula_from(if (logistic) ".daybreak_outcome" else outcome, roles$predictors)
  fit_one <- function(d) {
    if (logistic) d$.daybreak_outcome <- as.integer(d[[outcome]]) - 1L
    if (logistic) stats::glm(form, data = d, family = stats::binomial()) else stats::lm(form, data = d)
  }
  # mice builds formulas out of column names, so it works on plain stand-ins
  # and the reader's own names go back on before any model is fitted.
  working <- prepare_imputation_frame(frame)
  names(working) <- paste0("v", seq_along(columns))
  filled <- with_local_seed(seed, mice::mice(working, m = m, maxit = passes, seed = seed, printFlag = FALSE))
  fits <- lapply(seq_len(m), function(i) {
    d <- mice::complete(filled, i); names(d) <- columns
    if (anyNA(d[model_columns])) stop("Some blanks could not be filled, usually because two columns carry the same information. Remove one of them and run again.")
    fit_one(d)
  })
  if (any(!vapply(fits, function(f) all(is.finite(stats::coef(f))), logical(1)))) stop("A completed copy could not support every coefficient. Remove redundant predictors or rare categories.")
  pooled <- mice::pool(mice::as.mira(fits))
  table <- summary(pooled, conf.int = TRUE, conf.level = level)
  bounds <- table[, (ncol(table) - 1L):ncol(table)]
  if (all(c("conf.low", "conf.high") %in% names(table))) bounds <- table[c("conf.low", "conf.high")]
  coefs <- data.frame(Term = as.character(table$term), Estimate = table$estimate, Std_error = table$std.error, df = table$df, Statistic = table$statistic,
                      p = table$p.value, Lower = bounds[[1]], Upper = bounds[[2]], Missing_information = pooled$pooled$fmi, stringsAsFactors = FALSE)
  whole <- fit_one(frame[complete, , drop = FALSE])
  beside <- unname(stats::coef(whole)[coefs$Term])
  if (logistic) { coefs[c("Estimate", "Lower", "Upper")] <- exp(coefs[c("Estimate", "Lower", "Upper")]); beside <- exp(beside) }
  worst <- max(coefs$Missing_information, na.rm = TRUE); wanted <- ceiling(100 * worst)
  blanks <- sum(is.na(frame[model_columns]))
  checks <- rbind(
    check_row("Number of completed copies", if (m >= wanted) "Enough" else sprintf("At least %d would be steadier", wanted),
              sprintf("As much as %s of the information behind one coefficient is missing. A common guide asks for as many copies as that percentage.", fmt_pct(worst, 0)),
              if (m >= wanted) "ok" else "warn"),
    check_row("Rows with a blank", sprintf("%s of %s", format(sum(!complete), big.mark = ","), format(nrow(frame), big.mark = ",")),
              "Pooling assumes the blanks can be predicted from the columns supplied. If the reason a value is missing is the value itself, no filling method can repair that.",
              if (mean(!complete) <= 0.4) "note" else "warn"))
  names_code <- sprintf("columns <- c(%s)", paste(r_str(columns), collapse = ", "))
  factors <- columns[vapply(frame, function(x) !is.numeric(x), logical(1))]
  code <- c("library(mice)", names_code, "data_in <- df[columns]",
            sprintf("data_in <- data_in[rowSums(!is.na(data_in[c(%s)])) > 0, ]", paste(r_str(model_columns), collapse = ", ")),
            if (length(factors)) sprintf("for (v in c(%s)) data_in[[v]] <- droplevels(factor(data_in[[v]]))", paste(r_str(factors), collapse = ", ")),
            "names(data_in) <- paste0(\"v\", seq_along(columns))",
            sprintf("set.seed(%d)", seed),
            sprintf("filled <- mice(data_in, m = %d, maxit = %d, seed = %d, printFlag = FALSE)", m, passes, seed),
            sprintf("fits <- lapply(seq_len(%d), function(i) {", m), "  d <- complete(filled, i)", "  names(d) <- columns",
            if (logistic) sprintf("  d$.daybreak_outcome <- as.integer(d[[%s]]) - 1L", r_str(outcome)),
            if (logistic) sprintf("  glm(%s, data = d, family = binomial())", formula_string(form)) else sprintf("  lm(%s, data = d)", formula_string(form)), "})",
            sprintf("summary(pool(as.mira(fits)), conf.int = TRUE, conf.level = %s%s)", level, if (logistic) ", exponentiate = TRUE" else ""))
  result_record(method, nrow(frame), nrow(data) - nrow(frame), coefs,
                fit = data.frame(Metric = c("Rows used", "Complete rows", "Blank cells filled", "Completed copies", "Largest share of missing information"),
                                 Value = c(nrow(frame), sum(complete), blanks, m, worst)),
                checks = checks, plot_kind = "coefficients", plot_data = coefs,
                extras = list(outcome = outcome, predictors = roles$predictors, auxiliary = helpers, event = event, copies = m, passes = passes, seed = seed, blanks = blanks,
                              complete_rows = sum(complete), formula = formula_string(form),
                              complete_case = data.frame(Term = coefs$Term, Pooled = coefs$Estimate, Complete_rows_only = beside, stringsAsFactors = FALSE)),
                code = code)
}

analyze_pooled_linear <- function(data, roles, options) pooled_model("pooled_linear", data, roles, options)
analyze_pooled_logistic <- function(data, roles, options) pooled_model("pooled_logistic", data, roles, options)

# Models that share the coefficient figure.
DESIGN_MODELS <- c("survey_linear", "survey_logistic", "pooled_linear", "pooled_logistic")
