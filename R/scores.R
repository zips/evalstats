# Turning results files into a question-by-model score matrix.

pass_words <- c("1", "true", "t", "yes", "y", "pass", "passed", "correct", "right", "ok")
fail_words <- c("0", "false", "f", "no", "n", "fail", "failed", "incorrect", "wrong")

#' Convert scores to numbers
#'
#' Numbers stay as they are; `TRUE`/`FALSE` and words such as "pass", "fail",
#' "correct" and "incorrect" become 1 and 0.
#'
#' @param x A vector of scores.
#' @param what A name for the scores, used in error messages.
#' @return A numeric vector.
#' @keywords internal
as_score <- function(x, what = "score") {
  if (is.logical(x)) x <- as.numeric(x)
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) {
    words <- tolower(trimws(x))
    number <- suppressWarnings(as.numeric(words))
    number[words %in% pass_words] <- 1
    number[words %in% fail_words] <- 0
    bad <- which(is.na(number) & !is.na(x) & words != "")
    if (length(bad) > 0) {
      stop(sprintf("%s in row %d is \"%s\", which is not a number or a pass/fail word",
                   what, bad[1], x[bad[1]]), call. = FALSE)
    }
    number[!is.na(x) & words == ""] <- NA
    x <- number
  }
  if (!is.numeric(x)) stop(sprintf("%s must be numbers or pass/fail values", what), call. = FALSE)
  missing <- which(is.na(x))
  if (length(missing) > 0) {
    stop(sprintf("%s in row %d is empty; give failed or skipped answers a score (such as 0) or remove the row",
                 what, missing[1]), call. = FALSE)
  }
  as.numeric(x)
}

#' Read eval results into the shape compare_models() uses
#'
#' Accepts long data (one row per question and model) or wide data (one row per
#' question, one score column per model).
#'
#' @param data A data frame.
#' @param id Name of the column that identifies a question.
#' @param model Name of the column with the model name (long data).
#' @param score Name of the column with the score (long data).
#' @param cluster Optional name of a column that groups related questions, such
#'   as several questions about the same document.
#' @param wide `TRUE` for wide data, `FALSE` for long, `NA` to decide from the
#'   columns: data without the `model` and `score` columns is taken as wide.
#' @return A list with `scores` (a matrix, questions by models, `NA` where a
#'   model has no score), `cluster` (a vector for the rows, or `NULL`) and
#'   `models`.
#' @keywords internal
score_matrix <- function(data, id = "id", model = "model", score = "score", cluster = NULL, wide = NA) {
  if (!is.data.frame(data)) stop("data must be a data frame", call. = FALSE)
  if (nrow(data) == 0) stop("there are no results to compare", call. = FALSE)
  if (!id %in% names(data)) {
    stop(sprintf("there is no \"%s\" column for the question; name it with id = (or --id). Columns: %s",
                 id, paste(names(data), collapse = ", ")), call. = FALSE)
  }
  if (!is.null(cluster) && !cluster %in% names(data)) {
    stop(sprintf("there is no \"%s\" column for the cluster", cluster), call. = FALSE)
  }
  if (is.na(wide)) wide <- !(model %in% names(data) && score %in% names(data))

  if (wide) {
    candidates <- setdiff(names(data), c(id, cluster))
    # Columns that are not scores (a category, a document name) are not models.
    is_scores <- vapply(candidates, function(column) {
      !inherits(try(as_score(data[[column]]), silent = TRUE), "try-error")
    }, logical(1))
    model_columns <- candidates[is_scores]
    if (length(model_columns) < 2) {
      stop(sprintf("wide data needs a score column for each of at least two models; found %s",
                   if (length(model_columns) == 0) "none" else model_columns), call. = FALSE)
    }
    ids <- as.character(data[[id]])
    dup <- anyDuplicated(ids)
    if (dup > 0) stop(sprintf("question \"%s\" appears twice", ids[dup]), call. = FALSE)
    scores <- vapply(model_columns, function(m) as_score(data[[m]], sprintf("the score of %s", m)),
                     numeric(nrow(data)))
    scores <- matrix(scores, nrow = nrow(data), dimnames = list(ids, model_columns))
    groups <- if (is.null(cluster)) NULL else as.character(data[[cluster]])
    return(list(scores = scores, cluster = groups, models = model_columns))
  }

  for (column in c(model, score)) {
    if (!column %in% names(data)) {
      stop(sprintf("there is no \"%s\" column; name it with %s = (or --%s), or pass wide data",
                   column, if (column == model) "model" else "score",
                   if (column == model) "model" else "score"), call. = FALSE)
    }
  }
  ids <- as.character(data[[id]])
  models <- as.character(data[[model]])
  values <- as_score(data[[score]])
  key <- paste(ids, models, sep = "\r")
  dup <- anyDuplicated(key)
  if (dup > 0) {
    stop(sprintf("question \"%s\" has two scores for %s (row %d)", ids[dup], models[dup], dup), call. = FALSE)
  }
  model_names <- unique(models)
  question_ids <- unique(ids)
  scores <- matrix(NA_real_, nrow = length(question_ids), ncol = length(model_names),
                   dimnames = list(question_ids, model_names))
  scores[cbind(match(ids, question_ids), match(models, model_names))] <- values

  groups <- NULL
  if (!is.null(cluster)) {
    by_question <- tapply(as.character(data[[cluster]]), ids, unique, simplify = FALSE)
    mixed <- names(by_question)[lengths(by_question) > 1]
    if (length(mixed) > 0) {
      stop(sprintf("question \"%s\" is in more than one %s", mixed[1], cluster), call. = FALSE)
    }
    groups <- unlist(by_question)[question_ids]
    names(groups) <- NULL
  }
  list(scores = scores, cluster = groups, models = model_names)
}

#' Read a results file
#'
#' Reads CSV, TSV, JSON Lines or JSON (the last two need the jsonlite package).
#'
#' @param path Path to the file, or "-" for standard input (CSV).
#' @return A data frame.
#' @export
#' @examples
#' results <- read_results(system.file("extdata", "sample-evals.csv", package = "evalstats"))
#' head(results)
read_results <- function(path) {
  if (path != "-" && !file.exists(path)) stop(sprintf("no such file: %s", path), call. = FALSE)
  extension <- tolower(tools::file_ext(path))
  if (extension %in% c("jsonl", "ndjson", "json")) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("reading JSON needs the jsonlite package: install.packages(\"jsonlite\"), or use CSV", call. = FALSE)
    }
    data <- if (extension == "json") {
      jsonlite::fromJSON(path, simplifyDataFrame = TRUE)
    } else {
      jsonlite::stream_in(file(path), verbose = FALSE)
    }
    if (!is.data.frame(data)) stop(sprintf("%s does not hold a list of records", path), call. = FALSE)
    return(jsonlite::flatten(data))
  }
  separator <- if (extension %in% c("tsv", "tab")) "\t" else ","
  source <- if (path == "-") file("stdin") else path
  utils::read.csv(source, sep = separator, stringsAsFactors = FALSE, check.names = FALSE,
                  strip.white = TRUE, na.strings = c("NA", ""))
}
