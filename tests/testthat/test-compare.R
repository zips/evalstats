sample_file <- function() system.file("extdata", "sample-evals.csv", package = "evalstats")

test_that("model scores use Wilson intervals for pass/fail", {
  set.seed(1)
  data <- data.frame(id = 1:100, a = rep(c(1, 0), c(80, 20)), b = rbinom(100, 1, 0.5))
  result <- compare_models(data)
  row <- result$models[result$models$model == "a", ]
  wilson_reference <- stats::prop.test(80, 100, correct = FALSE)$conf.int
  expect_equal(c(row$lower, row$upper), as.numeric(wilson_reference), tolerance = 1e-9)
  expect_equal(row$mean, 0.8)
})

test_that("pass/fail pairs use the exact McNemar test", {
  # 15 questions only b got right, 5 only a got right, 80 both or neither.
  a <- c(rep(0, 15), rep(1, 5), rep(1, 60), rep(0, 20))
  b <- c(rep(1, 15), rep(0, 5), rep(1, 60), rep(0, 20))
  result <- compare_models(data.frame(id = 1:100, a = a, b = b))
  pair <- result$pairs
  expect_equal(pair$method, "exact McNemar")
  expect_equal(c(pair$wins, pair$losses, pair$ties), c(15, 5, 80))
  expect_equal(pair$p, stats::binom.test(15, 20, 0.5)$p.value)
  expect_equal(pair$difference, 0.10)
  expect_equal(pair$verdict, "b is better")
})

test_that("numeric scores match a paired t-test", {
  set.seed(2)
  a <- runif(60, 1, 10)
  b <- a + rnorm(60, 0.4, 1)
  result <- compare_models(data.frame(id = 1:60, a = a, b = b))
  reference <- stats::t.test(b, a, paired = TRUE)
  expect_false(result$binary)
  expect_equal(result$pairs$p, reference$p.value, tolerance = 1e-12)
  expect_equal(c(result$pairs$lower, result$pairs$upper), as.numeric(reference$conf.int), tolerance = 1e-12)
})

test_that("only questions both models answered are compared", {
  long <- data.frame(id = c(1, 1, 2, 2, 3, 4, 4), model = c("a", "b", "a", "b", "a", "a", "b"),
                     score = c(1, 0, 1, 1, 1, 0, 1))
  result <- compare_models(long)
  expect_equal(result$models$n, c(4, 3))
  expect_equal(result$pairs$n, 3)
})

test_that("clustered errors equal ordinary ones with one question per cluster", {
  set.seed(3)
  x <- rnorm(50)
  expect_equal(mean_se(x, cluster = as.character(1:50)), stats::sd(x) / sqrt(50))
  # Questions that move together in clusters give a larger error.
  shared <- rep(rnorm(10, sd = 2), each = 5)
  y <- shared + rnorm(50, sd = 0.3)
  groups <- rep(letters[1:10], each = 5)
  expect_gt(mean_se(y, groups), 1.5 * mean_se(y))
  expect_true(is.na(mean_se(1)))
})

test_that("several pairs are adjusted so the interval and the verdict agree", {
  set.seed(4)
  data <- data.frame(id = 1:300, a = rbinom(300, 1, 0.70), b = rbinom(300, 1, 0.75), c = rbinom(300, 1, 0.80))
  result <- compare_models(data)
  pairs <- result$pairs
  expect_equal(nrow(pairs), 3)
  expect_equal(pairs$p_adjusted, pmin(1, pairs$p * 3))
  numeric <- data.frame(id = 1:300, a = data$a + runif(300), b = data$b + runif(300), c = data$c + runif(300))
  p <- compare_models(numeric)$pairs
  excludes_zero <- p$lower > 0 | p$upper < 0
  expect_equal(excludes_zero, p$p_adjusted < 0.05)
})

test_that("a baseline is compared with every other model", {
  data <- data.frame(id = 1:40, base = rep(c(1, 0), 20), x = rep(c(1, 1), 20), y = rep(c(0, 0), 20))
  pairs <- compare_models(data, baseline = "base")$pairs
  expect_equal(pairs$a, c("base", "base"))
  expect_equal(pairs$b, c("x", "y"))
  expect_error(compare_models(data, baseline = "z"), "no results for the baseline \"z\"")
})

test_that("the sample shows why clusters matter", {
  results <- read_results(sample_file())
  plain <- compare_models(results)
  clustered <- compare_models(results, cluster = "doc")
  expect_equal(clustered$clusters, 80)
  expect_equal(plain$questions, 400)
  sol <- function(r) r$pairs[r$pairs$a == "gpt-6.1-terra" & r$pairs$b == "gpt-6.2-sol", ]
  expect_equal(sol(plain)$verdict, "gpt-6.2-sol is better")
  expect_equal(sol(clustered)$verdict, "no clear difference")
  expect_gt(sol(clustered)$se, sol(plain)$se_independent)
})

test_that("the printed summary reads well", {
  text <- format(compare_models(read_results(sample_file()), cluster = "doc"))
  expect_true(any(grepl("^3 models, 400 questions in 80 clusters, pass/fail scores$", text)))
  expect_true(any(grepl("claude-sonnet-5-5 vs gpt-6.1-terra +\\+8\\.8 pts", text)))
  expect_true(any(grepl("hard to tell from noise", text)))
  expect_true(any(grepl("Questions that share a doc are not independent", text)))
  expect_output(print(compare_models(data.frame(id = 1:5, a = c(1, 2, 3, 4, 5), b = c(2, 2, 4, 4, 6)))), "numeric scores")
})

test_that("bad input is explained", {
  expect_error(compare_models(data.frame(id = 1:3, model = "a", score = 1)), "only one model")
  expect_error(compare_models(data.frame(id = 1:3, a = 1, b = 0), level = 2), "level must be between")
  expect_error(compare_models(data.frame(id = 1, a = 1, b = 0)), "fewer than two of the same questions")
})
