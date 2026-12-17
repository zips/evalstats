test_that("scores can be numbers, booleans or pass/fail words", {
  expect_equal(as_score(c(1, 0, 0.5)), c(1, 0, 0.5))
  expect_equal(as_score(c(TRUE, FALSE)), c(1, 0))
  expect_equal(as_score(c("pass", "FAIL", "Correct", "incorrect", " yes ", "0.25")), c(1, 0, 1, 0, 1, 0.25))
  expect_error(as_score(c("pass", "maybe")), "row 2 is \"maybe\"")
  expect_error(as_score(c(1, NA)), "row 2 is empty")
  expect_error(as_score(c("1", "")), "row 2 is empty")
})

test_that("long data becomes a question-by-model matrix", {
  long <- data.frame(id = c("q1", "q1", "q2", "q2", "q3"), model = c("a", "b", "a", "b", "a"),
                     score = c(1, 0, 1, 1, 0))
  m <- score_matrix(long)
  expect_equal(m$models, c("a", "b"))
  expect_equal(unname(m$scores[, "b"]), c(0, 1, NA))
  expect_null(m$cluster)

  dup <- rbind(long, data.frame(id = "q1", model = "a", score = 0))
  expect_error(score_matrix(dup), "question \"q1\" has two scores for a")
  expect_error(score_matrix(long, id = "question"), "no \"question\" column")
})

test_that("wide data skips columns that are not scores", {
  wide <- data.frame(id = 1:3, topic = c("math", "law", "law"), a = c(1, 0, 1), b = c("pass", "pass", "fail"))
  m <- score_matrix(wide)
  expect_equal(m$models, c("a", "b"))
  expect_equal(unname(m$scores[, "b"]), c(1, 1, 0))
  expect_error(score_matrix(data.frame(id = 1:2, a = 1:2)), "at least two models")
})

test_that("clusters must be the same for every model's row of a question", {
  long <- data.frame(id = c("q1", "q1", "q2", "q2"), model = c("a", "b", "a", "b"),
                     score = c(1, 0, 1, 1), doc = c("d1", "d1", "d2", "d2"))
  expect_equal(score_matrix(long, cluster = "doc")$cluster, c("d1", "d2"))
  long$doc[2] <- "d9"
  expect_error(score_matrix(long, cluster = "doc"), "question \"q1\" is in more than one doc")
})

test_that("results files are read as CSV, TSV and JSON Lines", {
  csv <- tempfile(fileext = ".csv")
  writeLines(c("id,model,score", "q1,a,1", "q1,b,0"), csv)
  expect_equal(nrow(read_results(csv)), 2)

  tsv <- tempfile(fileext = ".tsv")
  writeLines(c("id\tmodel\tscore", "q1\ta\t1"), tsv)
  expect_equal(read_results(tsv)$model, "a")

  skip_if_not_installed("jsonlite")
  jsonl <- tempfile(fileext = ".jsonl")
  writeLines(c('{"id":"q1","model":"a","score":true}', '{"id":"q1","model":"b","score":false}'), jsonl)
  data <- read_results(jsonl)
  expect_equal(as_score(data$score), c(1, 0))
  expect_error(read_results("nope.csv"), "no such file")
})
