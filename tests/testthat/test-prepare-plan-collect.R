# Preparing data, planning a study, and collecting results ---------------------

iris <- load_sample("iris")

testthat::test_that("each kind of step does what the same change in R does", {
  steps <- list(make_step(iris, "filter", "Sepal.Length", c(5, 6), "between"))
  prepared <- apply_steps(iris, steps)
  testthat::expect_identical(nrow(prepared), sum(iris$Sepal.Length >= 5 & iris$Sepal.Length <= 6))
  bands <- make_step(iris, "bands", "Sepal.Length", name = "Size", cuts = "5, 6", band_names = "small, middle, large")
  sizes <- apply_steps(iris, list(bands))$Size
  testthat::expect_identical(as.integer(table(sizes)), c(sum(iris$Sepal.Length < 5), sum(iris$Sepal.Length >= 5 & iris$Sepal.Length < 6), sum(iris$Sepal.Length >= 6)))
  joined <- apply_steps(iris, list(make_step(iris, "recode", "Species", c("setosa", "virginica"), name = "other")))
  testthat::expect_identical(sum(joined$Species == "other"), 100L)
})

testthat::test_that("the exported script repeats the steps and the labels", {
  steps <- list(make_step(iris, "filter", "Sepal.Length", 5, ">="))
  data <- apply_steps(iris, steps)
  result <- run_labeled_analysis("one_way_anova", data, list(outcome = "Sepal.Length", group = "Species"), list(), c(Sepal.Length = "Sepal length (cm)"))
  result$preparation <- list(steps = steps, before = nrow(iris), after = nrow(data))
  folder <- tempfile("script")
  dir.create(folder)
  utils::write.csv(iris, file.path(folder, "your_data.csv"), row.names = FALSE)
  write_reproduction_script(result, file.path(folder, "analysis.R"))
  old <- setwd(folder)
  on.exit(setwd(old))
  output <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "analysis.R", stdout = TRUE, stderr = TRUE))
  testthat::expect_null(attr(output, "status"))
  testthat::expect_match(reproduction_script(result) |> paste(collapse = "\n"), "Sepal length (cm)", fixed = TRUE)
  testthat::expect_match(preparation_sentence(result), as.character(nrow(data)), fixed = TRUE)
})

testthat::test_that("altered steps and labels are refused", {
  good <- make_step(iris, "filter", "Sepal.Length", 5, unname(FILTER_OPERATORS)[1])
  testthat::expect_silent(validate_steps(list(good), names(iris)))
  hostile <- good
  hostile$values <- "5); system('true'); c(5"
  testthat::expect_error(validate_steps(list(hostile), names(iris)), "not readable")
  hostile <- good
  hostile$kind <- "system"
  testthat::expect_error(validate_steps(list(hostile), names(iris)), "not readable")
  testthat::expect_error(validate_steps(list(good), "Species"))
  testthat::expect_error(clean_labels(c(Sepal.Length = "Width", Sepal.Width = "Width"), names(iris)))
})

testthat::test_that("sample sizes match pwr and power.prop.test", {
  two <- plan_study("two_means", effect = 0.5)
  testthat::expect_equal(two$total, 2 * ceiling(stats::power.t.test(delta = 0.5, power = 0.8)$n))
  shares <- plan_study("two_proportions", effect = 0.45, base = 0.30)
  testthat::expect_equal(shares$total, 2 * ceiling(stats::power.prop.test(p1 = 0.30, p2 = 0.45, power = 0.8)$n), tolerance = 0.02)
  testthat::skip_if_not_installed("pwr")
  testthat::expect_equal(plan_study("anova", effect = 0.25, groups = 3)$total, 3 * ceiling(pwr::pwr.anova.test(k = 3, f = 0.25, power = 0.8)$n))
})

testthat::test_that("every design answers in a sentence and explains bad input", {
  for (design in names(PLAN_DESIGNS)) {
    plan <- plan_study(design, effect = if (design == "two_proportions") 0.45 else if (design == "mean_precision") 2 else if (grepl("precision", design)) 0.1 else 0.3)
    testthat::expect_match(plan$sentence, "^A study with .*\\.$", info = design)
    testthat::expect_silent(parse(text = plan$code))
    testthat::expect_s3_class(plan_plot(plan), "ggplot")
  }
  testthat::expect_error(plan_study("two_means", effect = NA))
  testthat::expect_error(plan_study("two_means", effect = 0.5, power = 80))
})

collected <- function() {
  one <- run_analysis("one_way_anova", iris, list(outcome = "Sepal.Length", group = "Species"), list())
  small <- run_analysis("linear_regression", iris, list(outcome = "Sepal.Length", predictors = "Petal.Length"), list())
  large <- run_analysis("linear_regression", iris, list(outcome = "Sepal.Length", predictors = c("Petal.Length", "Sepal.Width")), list())
  list(collection_item(one, 1), collection_item(small, 2), collection_item(large, 3), comparison_item(list(small, large), 4))
}

testthat::test_that("a collection numbers its tables straight through and writes a file", {
  items <- collected()
  document <- build_collection(items, "apa", first_table = 3)
  numbers <- unlist(lapply(document$blocks, function(b) if (identical(b$type, "table")) sub("^Table ([0-9]+).*", "\\1", runs_plain(b$caption$lines[[1]]))))
  testthat::expect_identical(as.integer(numbers), seq(3L, length.out = length(numbers)))
  file <- tempfile(fileext = ".docx")
  write_manuscript(document, file, "docx")
  testthat::expect_gt(file.size(file), 5000)
  testthat::expect_error(comparison_item(list(items[[1]]$result, items[[2]]$result), 5))
})

testthat::test_that("a session keeps labels, steps, and the collection", {
  steps <- list(make_step(iris, "filter", "Sepal.Length", 5, unname(FILTER_OPERATORS)[1]))
  prepared <- apply_steps(iris, steps)
  labels <- c(Sepal.Length = "Sepal length (cm)")
  saved_result <- run_analysis("one_way_anova", prepared, list(outcome = "Sepal.Length", group = "Species"), list())
  build <- function(...) new_daybreak_session(
    data = prepared, data_name = "Iris", data_source = "sample", sample_id = "iris", method_id = "one_way_anova",
    roles = list(outcome = "Sepal.Length", group = "Species"), options = list(),
    result = saved_result, narrative = build_narrative(saved_result), accessible = build_accessible_explanation(saved_result), ...)
  saved <- build(base_data = iris, steps = steps, labels = labels, collection = collected())
  testthat::expect_silent(validate_daybreak_session(saved))
  testthat::expect_identical(apply_steps(saved$base_data, saved$steps), prepared)
  testthat::expect_silent(validate_daybreak_session(build()))
  testthat::expect_error(validate_daybreak_session(build(steps = steps)), "without the data")
  testthat::expect_error(validate_daybreak_session(build(collection = list(list(id = 1, kind = "code")))), "not readable")
  testthat::expect_error(validate_daybreak_session(build(labels = "loose")), "not readable")
})
