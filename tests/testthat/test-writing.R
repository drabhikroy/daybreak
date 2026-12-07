testthat::test_that("every file follows the house writing standards", {
  # The rules (no em or en dashes, no contractions, no blocked words,
  # American spelling) come from house-standards/, the copy every app
  # carries, and standards.config.json names the files they cover. The
  # runner reads each file as UTF-8 whatever the locale, so the result is the
  # same on any machine.
  root <- project_path(".")
  output <- suppressWarnings(system2("python3",
    c(file.path(root, "house-standards", "standards.py"), "--root", root),
    stdout = TRUE, stderr = TRUE))
  findings <- output[!grepl("^[0-9]+ findings$", output)]
  testthat::expect_identical(findings, character(0), info = paste(findings, collapse = "\n"))
})
