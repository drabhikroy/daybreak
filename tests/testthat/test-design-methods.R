# Survey weights, pooled models, and Table 1 -----------------------------------
#
# Each value is compared with the package called directly or with the formula
# worked out here, never with an earlier Daybreak answer.

near <- function(ours, theirs) testthat::expect_equal(unname(as.numeric(ours)), unname(as.numeric(theirs)), tolerance = 1e-6)

school_design <- function() {
  schools <- load_sample("schools")
  list(data = schools, design = survey::svydesign(ids = ~1, strata = ~level, weights = ~weight, data = schools))
}
survey_roles <- function(...) c(list(...), list(weights = "weight", strata = "level", psu = ""))

testthat::test_that("weighted averages and models match the survey package", {
  testthat::skip_if_not_installed("survey")
  s <- school_design()
  ours <- run_analysis("survey_means", s$data, survey_roles(variables = "score_2000", group = ""), list())
  theirs <- survey::svymean(~score_2000, s$design)
  near(ours$estimates$Estimate[1], stats::coef(theirs))
  near(ours$estimates$Std_error[1], survey::SE(theirs))

  ours <- run_analysis("survey_linear", s$data, survey_roles(outcome = "score_2000", predictors = c("free_meals_percent", "enrollment")), list())
  fit <- survey::svyglm(score_2000 ~ free_meals_percent + enrollment, s$design)
  near(ours$estimates$Estimate, stats::coef(fit))
  near(c(ours$estimates$Lower, ours$estimates$Upper), stats::confint(fit))

  ours <- run_analysis("survey_logistic", s$data, survey_roles(outcome = "met_growth_target", predictors = "free_meals_percent"), list())
  fit <- survey::svyglm(I(met_growth_target == levels(factor(met_growth_target))[2]) ~ free_meals_percent, s$design, family = stats::quasibinomial())
  near(ours$estimates$Estimate, exp(stats::coef(fit)))
})

testthat::test_that("a stratum may also be a predictor", {
  testthat::skip_if_not_installed("survey")
  result <- run_analysis("survey_linear", school_design()$data, survey_roles(outcome = "score_2000", predictors = c("free_meals_percent", "level")), list())
  testthat::expect_gt(nrow(result$estimates), 3L)
})

testthat::test_that("pooled estimates follow Rubin's rules", {
  testthat::skip_if_not_installed("mice")
  air <- load_sample("air")
  ours <- run_analysis("pooled_linear", air, list(outcome = "Ozone", predictors = c("Temp", "Wind"), auxiliary = "Solar.R"), list(pool_copies = 6, pool_passes = 4, random_seed = 7))
  work <- air[c("Ozone", "Temp", "Wind", "Solar.R")]
  work <- work[rowSums(!is.na(work[1:3])) > 0, ]
  names(work) <- paste0("v", 1:4)
  copies <- mice::mice(work, m = 6, maxit = 4, seed = 7, printFlag = FALSE)
  fits <- lapply(1:6, function(i) stats::lm(v1 ~ v2 + v3, mice::complete(copies, i)))
  values <- sapply(fits, stats::coef)
  within <- rowMeans(sapply(fits, function(f) diag(stats::vcov(f))))
  near(ours$estimates$Estimate, rowMeans(values))
  near(ours$estimates$Std_error, sqrt(within + (1 + 1 / 6) * apply(values, 1, stats::var)))
})

testthat::test_that("standardized differences follow their definitions", {
  lung <- load_sample("lung")
  result <- run_analysis("table_one", lung, list(variables = c("age", "celltype"), group = "trt"), list())
  parts <- split(lung$age, lung$trt)
  near(result$extras$gaps$age, abs(mean(parts[[1]]) - mean(parts[[2]])) / sqrt((stats::var(parts[[1]]) + stats::var(parts[[2]])) / 2))
  value <- rep(c("y", "n"), c(60, 140))
  group <- rep(c("a", "b", "a", "b"), c(20, 40, 80, 60))
  near(standardized_difference(value, group), 0.2 / sqrt((0.2 * 0.8 + 0.4 * 0.6) / 2))
})

# The verdict was once read from the first row of a model, which is the
# intercept. An outcome far from zero then looked like a finding every time.
testthat::test_that("a model verdict is judged on a predictor and not the intercept", {
  set.seed(41)
  data <- data.frame(score = stats::rnorm(80, 100, 10), noise = stats::rnorm(80))
  result <- run_analysis("linear_regression", data, list(outcome = "score", predictors = "noise"), list())
  testthat::expect_lt(result$estimates$p[1], 0.001)
  testthat::expect_gt(result$estimates$p[2], 0.05)
  testthat::expect_identical(verdict_sentence(result), "These rows do not settle whether noise is linked to score.")
  testthat::expect_false(identical(result_verdict(result)$label, "Clear signal"))
})

testthat::test_that("table headings on screen are words", {
  shown <- names(readable_headings(data.frame(Omega_squared = 1, Std_error = 2, check.names = FALSE)))
  testthat::expect_identical(shown[1], "Omega squared")
  testthat::expect_false(any(grepl("_", shown, fixed = TRUE)))
})

testthat::test_that("the note under a figure describes that figure", {
  cars <- load_sample("cars")
  model <- run_analysis("linear_regression", cars, list(outcome = "mpg", predictors = c("wt", "hp")), list())
  testthat::expect_match(figure_note(model, "x"), "check on the model", fixed = TRUE)
  kinds <- regmatches(paste(deparse(analysis_plot), collapse = " "), gregexpr("[a-z_]+(?= = plot_)", paste(deparse(analysis_plot), collapse = " "), perl = TRUE))[[1]]
  same <- c("moderation", "ml_regression", "clusters", "time_series", "equivalence", "agreement", "meta", "survey_means")
  for (kind in setdiff(kinds, same)) {
    note <- figure_note(list(method = "none", plot_kind = kind, extras = list()), "generic")
    testthat::expect_false(identical(note, "generic"), info = kind)
  }
})

# Reading reactive state in a flush callback without isolate() ends the process,
# and the only symptom in the browser is a lost connection.
testthat::test_that("flush callbacks never read state outside a reactive context", {
  app <- paste(readLines(project_path("app.R"), warn = FALSE), collapse = "\n")
  bodies <- unlist(regmatches(app, gregexpr("(?s)onFlushed\\(function\\(\\) \\{.*?\\}, once = TRUE\\)", app, perl = TRUE)))
  testthat::expect_gte(length(bodies), 3L)
  reads <- gsub("isolate\\(state\\$[a-z_]+\\)", "", bodies)
  reads <- gsub("state\\$[a-z_]+ <- ", "", reads)
  testthat::expect_false(any(grepl("state$", reads, fixed = TRUE)))
})
