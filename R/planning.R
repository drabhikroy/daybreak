# Planning a study ------------------------------------------------------------
#
# How many people are needed is asked before there is any data, so none of this
# touches the loaded file. Two kinds of answer are offered. Power says how often
# a study would detect an effect of a stated size. Precision says how narrow the
# interval would be, which is the better question when the point is to measure
# something and not to test it.
#
# The formulas are written out in base R so that the exported lines run without
# Daybreak or any extra package. The tests compare them with the pwr package.

PLAN_DESIGNS <- list(
  two_means = list(label = "Two separate groups, a numeric outcome", effect = "Difference in standard deviations (Cohen's d)", default = 0.5, groups = 2L, power = TRUE),
  paired_means = list(label = "The same people measured twice", effect = "Change in standard deviations of the change", default = 0.3, groups = 1L, power = TRUE),
  two_proportions = list(label = "Two separate groups, a yes or no outcome", effect = "Share in the second group", default = 0.45, groups = 2L, power = TRUE),
  anova = list(label = "Three or more separate groups, a numeric outcome", effect = "Spread of the group averages (Cohen's f)", default = 0.25, groups = NA, power = TRUE),
  correlation = list(label = "Two numeric columns, a correlation", effect = "Correlation", default = 0.3, groups = 1L, power = TRUE),
  regression = list(label = "Several predictors, a numeric outcome", effect = "Share of variation the tested predictors explain (partial R squared)", default = 0.1, groups = 1L, power = TRUE),
  mean_precision = list(label = "Measure one average precisely", effect = "Margin of error, in outcome units", default = 2, groups = 1L, power = FALSE),
  share_precision = list(label = "Measure one percentage precisely", effect = "Margin of error, as a share", default = 0.05, groups = 1L, power = FALSE),
  correlation_precision = list(label = "Measure one correlation precisely", effect = "Margin of error", default = 0.1, groups = 1L, power = FALSE)
)

# Power for a given number per group. One function covers every design so that
# solving for the sample, the power, or the effect all use the same arithmetic.
plan_power <- function(design, n, effect, alpha = 0.05, base = 0.30, groups = 3, tested = 1, others = 0) {
  switch(design,
    two_means = {
      df <- 2 * n - 2; if (df < 1) return(0)
      cut <- stats::qt(1 - alpha / 2, df); shift <- abs(effect) * sqrt(n / 2)
      suppressWarnings(stats::pt(cut, df, shift, lower.tail = FALSE) + stats::pt(-cut, df, shift))
    },
    paired_means = {
      df <- n - 1; if (df < 1) return(0)
      cut <- stats::qt(1 - alpha / 2, df); shift <- abs(effect) * sqrt(n)
      suppressWarnings(stats::pt(cut, df, shift, lower.tail = FALSE) + stats::pt(-cut, df, shift))
    },
    two_proportions = {
      middle <- (base + effect) / 2; gap <- abs(base - effect)
      flat <- stats::qnorm(1 - alpha / 2) * sqrt(2 * middle * (1 - middle)); real <- sqrt(base * (1 - base) + effect * (1 - effect))
      stats::pnorm((sqrt(n) * gap - flat) / real) + stats::pnorm((-sqrt(n) * gap - flat) / real)
    },
    anova = {
      df2 <- groups * (n - 1); if (df2 < 1) return(0)
      stats::pf(stats::qf(1 - alpha, groups - 1, df2), groups - 1, df2, ncp = effect^2 * n * groups, lower.tail = FALSE)
    },
    correlation = {
      if (n < 4) return(0)
      cut <- stats::qt(1 - alpha / 2, n - 2); edge <- atanh(sqrt(cut^2 / (cut^2 + n - 2)))
      r <- abs(effect); shift <- atanh(r) + r / (2 * (n - 1))
      stats::pnorm((shift - edge) * sqrt(n - 3)) + stats::pnorm((-shift - edge) * sqrt(n - 3))
    },
    regression = {
      df2 <- n - tested - others - 1; if (df2 < 1) return(0)
      strength <- effect / (1 - effect)
      stats::pf(stats::qf(1 - alpha, tested, df2), tested, df2, ncp = strength * n, lower.tail = FALSE)
    })
}

# Half the width of the interval a study of n rows would give.
plan_margin <- function(design, n, level = 0.95, spread = 10, share = 0.5, r = 0.3) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  switch(design,
    mean_precision = if (n < 2) Inf else stats::qt(1 - (1 - level) / 2, n - 1) * spread / sqrt(n),
    # Wilson's interval, which stays inside 0 and 1 for a small share.
    share_precision = z * sqrt(share * (1 - share) / n + z^2 / (4 * n^2)) / (1 + z^2 / n),
    correlation_precision = if (n < 5) Inf else (tanh(atanh(r) + z / sqrt(n - 3)) - tanh(atanh(r) - z / sqrt(n - 3))) / 2)
}

smallest_n <- function(enough, start = 2L, ceiling = 5e6) {
  high <- start
  while (!enough(high)) {
    high <- high * 2
    if (high > ceiling) stop("This would need more than five million rows. Try a larger effect or a wider margin.")
  }
  low <- max(start, floor(high / 2))
  while (low < high) {
    middle <- floor((low + high) / 2)
    if (enough(middle)) high <- middle else low <- middle + 1
  }
  as.numeric(high)
}

between <- function(x, low, high, message, open = TRUE) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1L || !is.finite(x) || (if (open) x <= low || x >= high else x < low || x > high)) stop(message)
  x
}

# Returns the answer, the sentence for a methods section, and the lines of R.
plan_study <- function(design, solve = "size", effect = NULL, n = NULL, power = 0.8, alpha = 0.05, base = 0.30, groups = 3, tested = 1, others = 0,
                       level = 0.95, spread = 10, share = 0.5, r = 0.3, cluster_size = 1, icc = 0, dropout = 0) {
  spec <- PLAN_DESIGNS[[design]]
  if (is.null(spec)) stop("Choose a study design.")
  if (!spec$power) solve <- "size"
  alpha <- between(alpha, 0, 0.5, "The false alarm rate has to be between 0 and 0.5.")
  power <- between(power, 0.05, 0.9999, "Power has to be between 0.05 and 0.9999.")
  level <- between(level, 0.5, 0.9999, "The confidence level has to be between 0.5 and 0.9999.")
  dropout <- between(dropout, 0, 0.95, "Dropout has to be between 0 and 0.95.", FALSE)
  icc <- between(icc, 0, 1, "The similarity within clusters has to be between 0 and 1.", FALSE)
  cluster_size <- between(cluster_size, 1, 1e5, "The number of people per cluster has to be 1 or more.", FALSE)
  if (design == "anova") groups <- round(between(groups, 3, 50, "Enter between 3 and 50 groups.", FALSE))
  if (design == "regression") {
    tested <- round(between(tested, 1, 100, "Enter between 1 and 100 tested predictors.", FALSE))
    others <- round(between(others, 0, 100, "Enter between 0 and 100 other predictors.", FALSE))
  }
  if (design == "two_proportions") base <- between(base, 0, 1, "The first share has to be between 0 and 1.")
  if (design == "mean_precision") spread <- between(spread, 0, 1e12, "The standard deviation has to be more than 0.")
  if (design == "share_precision") share <- between(share, 0, 1, "The expected share has to be between 0 and 1.")
  if (design == "correlation_precision") r <- between(r, -1, 1, "The expected correlation has to be between -1 and 1.")
  if (solve != "effect" || !spec$power) {
    limits <- switch(design, two_proportions = c(0, 1), correlation = c(-1, 1), regression = c(0, 1), share_precision = c(0, 0.5), correlation_precision = c(0, 1), mean_precision = c(0, 1e12), anova = c(0, 10), c(-10, 10))
    effect <- between(effect, limits[1], limits[2], sprintf("%s has to be between %s and %s.", sub(" \\(.*", "", sub(",.*", "", spec$effect)), limits[1], format(limits[2], scientific = FALSE)))
    if (effect == 0 || (design == "two_proportions" && effect == base)) stop("An effect of nothing cannot be detected by any study. Enter the smallest effect that would matter.")
  }
  arms <- if (design == "anova") groups else spec$groups
  at <- function(n, e) plan_power(design, n, e, alpha, base, groups, tested, others)
  inflation <- 1 + (cluster_size - 1) * icc
  if (spec$power && solve != "size") {
    n <- between(n, 2, 5e6, "Enter the number of people in each group, 2 or more.", FALSE)
    # Clustering and dropout shrink what a fixed sample is worth.
    worth <- n * (1 - dropout) / inflation
    if (solve == "power") power <- at(worth, effect)
    else {
      top <- switch(design, two_proportions = 1 - 1e-6, correlation = , regression = 1 - 1e-6, 20)
      start <- if (design == "two_proportions") base + 1e-6 else 1e-6
      if (at(worth, top) < power) stop("A study this size cannot reach that power for any effect. Add people or lower the power.")
      effect <- stats::uniroot(function(e) at(worth, e) - power, c(start, top), tol = 1e-8)$root
    }
    need <- worth; recruit <- n
  } else {
    enough <- if (spec$power) function(k) at(k, effect) >= power else function(k) plan_margin(design, k, level, spread, share, r) <= effect
    need <- smallest_n(enough)
    recruit <- ceiling(need * inflation / (1 - dropout) - 1e-9)
  }
  out <- list(design = design, solve = solve, effect = effect, power = power, alpha = alpha, base = base, groups = groups, tested = tested, others = others, level = level,
              spread = spread, share = share, r = r, cluster_size = cluster_size, icc = icc, dropout = dropout, inflation = inflation,
              need = need, recruit = recruit, arms = arms, total = recruit * arms, is_power = spec$power)
  out$sentence <- plan_sentence(out)
  out$code <- plan_code(out)
  out
}

plan_effect_words <- function(p) {
  switch(p$design,
    two_means = sprintf("a standardized difference of %s", fmt_num(abs(p$effect), 2)), paired_means = sprintf("a standardized change of %s", fmt_num(abs(p$effect), 2)),
    two_proportions = sprintf("a difference between %s and %s", fmt_pct(p$base), fmt_pct(p$effect)), anova = sprintf("a Cohen's f of %s", fmt_num(p$effect, 2)),
    correlation = sprintf("a correlation of %s", fmt_num(p$effect, 2)),
    regression = sprintf("%s of the variation explained by %d predictor%s", fmt_pct(p$effect), p$tested, if (p$tested == 1) "" else "s"))
}

plan_sentence <- function(p) {
  count <- function(x) format(x, big.mark = ",", scientific = FALSE)
  who <- if (p$arms > 1) sprintf("%s people in each of %d groups, or %s in all,", count(p$recruit), p$arms, count(p$total)) else sprintf("%s people", count(p$recruit))
  main <- if (p$is_power) sprintf("A study with %s has %s power to detect %s, with a two-sided false alarm rate of %s.", who, fmt_pct(p$power, if (p$solve == "size") 0 else 1), plan_effect_words(p), p$alpha)
    else sprintf("A study with %s would estimate %s to within %s, with %s%% confidence.", who,
                 switch(p$design, mean_precision = sprintf("an average with a standard deviation of %s", number_text(p$spread)), share_precision = sprintf("a share near %s", fmt_pct(p$share)), correlation_precision = sprintf("a correlation near %s", fmt_num(p$r, 2))),
                 if (p$design == "share_precision") sprintf("%s percentage points", number_text(round(100 * p$effect, 2))) else number_text(signif(p$effect, 4)), conf_percent(p$level))
  if (p$design %in% c("anova", "regression")) main <- sub("a two-sided false", "a false", main)
  extra <- c(if (p$inflation > 1) sprintf("sampling in clusters of %s with an intraclass correlation of %s", number_text(p$cluster_size), number_text(p$icc)),
             if (p$dropout > 0) sprintf("%s of people dropping out", fmt_pct(p$dropout, 0)))
  if (length(extra)) paste0(main, " This allows for ", paste(extra, collapse = " and "), ".") else main
}

plan_code <- function(p) {
  g <- function(x) format(x, digits = 10, trim = TRUE, scientific = FALSE)
  lines <- switch(p$design,
    two_means = sprintf("power.t.test(n = %s, delta = %s, sd = 1, sig.level = %s, strict = TRUE)", g(p$need), g(abs(p$effect)), g(p$alpha)),
    paired_means = sprintf("power.t.test(n = %s, delta = %s, sd = 1, sig.level = %s, type = \"paired\", strict = TRUE)", g(p$need), g(abs(p$effect)), g(p$alpha)),
    two_proportions = sprintf("power.prop.test(n = %s, p1 = %s, p2 = %s, sig.level = %s, strict = TRUE)", g(p$need), g(p$base), g(p$effect), g(p$alpha)),
    anova = c(sprintf("n <- %s; k <- %s; f <- %s", g(p$need), g(p$groups), g(p$effect)),
              sprintf("pf(qf(1 - %s, k - 1, k * (n - 1)), k - 1, k * (n - 1), ncp = f^2 * n * k, lower.tail = FALSE)", g(p$alpha))),
    correlation = c(sprintf("n <- %s; r <- %s", g(p$need), g(abs(p$effect))), sprintf("cut <- qt(1 - %s / 2, n - 2)", g(p$alpha)),
                    "edge <- atanh(sqrt(cut^2 / (cut^2 + n - 2))); shift <- atanh(r) + r / (2 * (n - 1))",
                    "pnorm((shift - edge) * sqrt(n - 3)) + pnorm((-shift - edge) * sqrt(n - 3))"),
    regression = c(sprintf("n <- %s; tested <- %s; others <- %s; r2 <- %s", g(p$need), g(p$tested), g(p$others), g(p$effect)), "df2 <- n - tested - others - 1",
                   sprintf("pf(qf(1 - %s, tested, df2), tested, df2, ncp = r2 / (1 - r2) * n, lower.tail = FALSE)", g(p$alpha))),
    mean_precision = sprintf("qt(1 - (1 - %s) / 2, %s - 1) * %s / sqrt(%s)", g(p$level), g(p$need), g(p$spread), g(p$need)),
    share_precision = c(sprintf("n <- %s; p <- %s; z <- qnorm(1 - (1 - %s) / 2)", g(p$need), g(p$share), g(p$level)), "z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)"),
    correlation_precision = c(sprintf("n <- %s; r <- %s; z <- qnorm(1 - (1 - %s) / 2)", g(p$need), g(p$r), g(p$level)), "(tanh(atanh(r) + z / sqrt(n - 3)) - tanh(atanh(r) - z / sqrt(n - 3))) / 2"))
  c(if (p$is_power) "# Returns the power of the study." else "# Returns the margin of error.", lines,
    if (p$inflation > 1 || p$dropout > 0) c("# People to recruit in each group after clustering and dropout.", sprintf("ceiling(%s * (1 + (%s - 1) * %s) / (1 - %s))", g(p$need), g(p$cluster_size), g(p$icc), g(p$dropout))))
}

# Power or margin across a range of sample sizes. The curve shows how much a few
# more people would buy, which one number cannot.
plan_plot <- function(p, mode = "dark", palette = "standard") {
  style <- plot_style(mode, palette)
  sizes <- unique(pmax(2, round(seq(max(2, p$recruit * 0.2), p$recruit * 2, length.out = 90))))
  worth <- sizes * (1 - p$dropout) / p$inflation
  value <- if (p$is_power) vapply(worth, function(k) plan_power(p$design, k, p$effect, p$alpha, p$base, p$groups, p$tested, p$others), numeric(1))
    else vapply(worth, function(k) plan_margin(p$design, k, p$level, p$spread, p$share, p$r), numeric(1))
  d <- data.frame(People = sizes, Value = value); d <- d[is.finite(d$Value), ]
  mark <- data.frame(People = p$recruit, Value = if (p$is_power) plan_power(p$design, p$recruit * (1 - p$dropout) / p$inflation, p$effect, p$alpha, p$base, p$groups, p$tested, p$others)
                                                 else plan_margin(p$design, p$recruit * (1 - p$dropout) / p$inflation, p$level, p$spread, p$share, p$r))
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = .data$People, y = .data$Value)) +
    ggplot2::geom_line(color = style$colors[2], linewidth = 1.2) +
    ggplot2::geom_segment(data = mark, ggplot2::aes(xend = .data$People, y = 0, yend = .data$Value), color = style$muted, linetype = "22") +
    ggplot2::geom_point(data = mark, color = style$colors[1], size = 4) +
    ggplot2::scale_x_continuous(labels = scales::comma) +
    ggplot2::labs(title = if (p$is_power) "Power at each sample size" else "Margin of error at each sample size", x = if (p$arms > 1) "People in each group" else "People", y = NULL)
  if (p$is_power) plot <- plot + ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1))
  else plot <- plot + ggplot2::expand_limits(y = 0)
  plot + theme_daybreak(style)
}
