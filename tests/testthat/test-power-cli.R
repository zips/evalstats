test_that("question counts follow the paired formulas", {
  # Numeric scores: close to power.t.test, which uses the t distribution.
  n <- examples_needed(0.5, sd = 2)
  reference <- stats::power.t.test(delta = 0.5, sd = 2, power = 0.8, type = "paired")$n
  expect_true(abs(n - reference) <= 3)

  # Pass/fail with a known disagreement rate (Connor's formula).
  disc <- 0.10
  expected <- ceiling((stats::qnorm(0.975) * sqrt(disc) + stats::qnorm(0.8) * sqrt(disc - 0.03^2))^2 / 0.03^2)
  expect_equal(examples_needed(0.03, discordant = disc), expected)

  # Models that fail independently disagree more, so need more questions.
  expect_gt(examples_needed(0.03, base = 0.8), examples_needed(0.03, base = 0.8, discordant = 0.10))
  expect_equal(examples_needed(0.03, base = 0.8, discordant = 0.10, design_effect = 2),
               2 * examples_needed(0.03, base = 0.8, discordant = 0.10))
  expect_equal(examples_needed(-0.03, discordant = 0.1), examples_needed(0.03, discordant = 0.1))
  expect_error(examples_needed(0.05, discordant = 0.02), "at least delta")
  expect_error(examples_needed(0.03), "give base")
  expect_error(examples_needed(0), "non-zero")
})

cli <- function(...) {
  status <- NULL
  output <- capture.output(messages <- capture.output(status <- main(c(...)), type = "message"))
  list(status = status, output = paste(output, collapse = "\n"), messages = paste(messages, collapse = "\n"))
}

test_that("the command line compares files", {
  file <- system.file("extdata", "sample-evals.csv", package = "evalstats")
  run <- cli("compare", file, "--cluster", "doc")
  expect_equal(run$status, 0L)
  expect_match(run$output, "claude-sonnet-5-5 is better")

  skip_if_not_installed("jsonlite")
  json <- jsonlite::fromJSON(cli("compare", file, "--json", "--baseline=gpt-6.2-sol")$output)
  expect_equal(json$pairs$a, c("gpt-6.2-sol", "gpt-6.2-sol"))
  expect_equal(json$questions, 400)
  expect_equal(nrow(json$models), 3)
})

test_that("--fail-if-worse fails a model that is clearly worse than the baseline", {
  file <- system.file("extdata", "sample-evals.csv", package = "evalstats")
  worse <- cli("compare", file, "--baseline", "claude-sonnet-5-5", "--fail-if-worse")
  expect_equal(worse$status, 1L)
  expect_match(worse$messages, "clearly worse than claude-sonnet-5-5: gpt-6.1-terra")
  fine <- cli("compare", file, "--baseline", "gpt-6.1-terra", "--fail-if-worse")
  expect_equal(fine$status, 0L)
})

test_that("the command line plans eval sizes", {
  run <- cli("power", "--delta", "0.03", "--base", "0.8", "--discordant", "0.1")
  expect_equal(run$status, 0L)
  expect_match(run$output, sprintf("about %s questions", format(examples_needed(0.03, discordant = 0.1), big.mark = ",")))
  file <- system.file("extdata", "sample-evals.csv", package = "evalstats")
  expect_match(cli("power", file, "--delta", "0.02")$output, "per-question differences vary")
})

test_that("usage errors exit with 2 and say what is wrong", {
  expect_equal(cli()$status, 2L)
  expect_match(cli("frob")$messages, "unknown command frob")
  expect_match(cli("compare")$messages, "give the results file")
  expect_match(cli("compare", "x.csv", "--colour", "red")$messages, "unknown option --colour")
  expect_match(cli("power")$messages, "give --delta")
  expect_match(cli("compare", "x.csv", "--level", "7")$messages, "--level must be a number from 0.5 to 0.9999")
  expect_equal(cli("--help")$status, 0L)
})

test_that("JSON output escapes text and writes numbers plainly", {
  expect_equal(to_json(list(a = 1, b = "x\"y", c = NA, d = TRUE, e = c(1, 2))), "{\"a\":1,\"b\":\"x\\\"y\",\"c\":null,\"d\":true,\"e\":[1,2]}")
  expect_equal(to_json(data.frame(m = c("a", "b"), n = c(1.5, 2))), "[{\"m\":\"a\",\"n\":1.5},{\"m\":\"b\",\"n\":2}]")
})
