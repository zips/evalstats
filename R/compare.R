# The statistics.

#' Standard error of a mean, optionally clustered
#'
#' With clusters, the questions in a cluster are not treated as independent:
#' the error is built from the sum of deviations in each cluster, with the
#' usual G / (G - 1) small-sample correction. With one question per cluster it
#' equals the ordinary standard error.
#'
#' @param x Numbers.
#' @param cluster Optional cluster labels, one per number.
#' @return The standard error.
#' @keywords internal
mean_se <- function(x, cluster = NULL) {
  n <- length(x)
  if (n < 2) return(NA_real_)
  if (is.null(cluster)) return(stats::sd(x) / sqrt(n))
  totals <- tapply(x - mean(x), cluster, sum)
  groups <- length(totals)
  if (groups < 2) return(NA_real_)
  sqrt(sum(totals^2) * groups / (groups - 1)) / n
}

#' Wilson score interval for a proportion
#' @param successes,n Counts.
#' @param level Confidence level.
#' @return A two-element vector.
#' @keywords internal
wilson <- function(successes, n, level = 0.95) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- successes / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(centre - half, centre + half)
}

#' Compare models scored on the same eval questions
#'
#' For each model: its mean score with a confidence interval. For each pair of
#' models: the difference on the questions both answered, with a confidence
#' interval, a p-value and a verdict. Pass/fail scores without clusters use the
#' exact McNemar test (a binomial test on the questions where the two models
#' disagree); everything else uses a paired t-test with clustered standard
#' errors when `cluster` is given. With more than one pair, p-values and
#' intervals are adjusted for the number of comparisons (Bonferroni), so a
#' verdict and its interval always agree.
#'
#' @inheritParams score_matrix
#' @param data Results: long (one row per question and model) or wide (one
#'   row per question, one score column per model). See [read_results()].
#' @param baseline Optional model name: compare every other model to it
#'   instead of comparing all pairs.
#' @param level Confidence level for intervals and verdicts.
#' @param power Power used for the smallest detectable difference.
#' @return An object of class `evalstats_comparison`: a list with data frames
#'   `models` and `pairs` and the settings used. Print it for a summary.
#' @export
#' @examples
#' results <- read_results(system.file("extdata", "sample-evals.csv", package = "evalstats"))
#' compare_models(results, cluster = "doc")
compare_models <- function(data, id = "id", model = "model", score = "score", cluster = NULL,
                           wide = NA, baseline = NULL, level = 0.95, power = 0.8) {
  if (!is.numeric(level) || level <= 0 || level >= 1) stop("level must be between 0 and 1, such as 0.95", call. = FALSE)
  m <- score_matrix(data, id, model, score, cluster, wide)
  scores <- m$scores
  models <- m$models
  if (length(models) < 2) stop("there are results for only one model; give at least two", call. = FALSE)
  binary <- all(scores %in% c(0, 1, NA))
  alpha <- 1 - level

  summaries <- lapply(models, function(name) {
    answered <- !is.na(scores[, name])
    x <- scores[answered, name]
    groups <- if (is.null(m$cluster)) NULL else m$cluster[answered]
    n <- length(x)
    se <- mean_se(x, groups)
    if (binary && is.null(groups)) {
      ci <- wilson(sum(x), n, level)
    } else {
      df <- if (is.null(groups)) n - 1 else length(unique(groups)) - 1
      half <- if (df >= 1) stats::qt(1 - alpha / 2, df) * se else NA_real_
      ci <- mean(x) + c(-half, half)
    }
    data.frame(model = name, n = n, mean = mean(x), se = se, se_independent = mean_se(x),
               lower = ci[1], upper = ci[2], stringsAsFactors = FALSE)
  })
  model_table <- do.call(rbind, summaries)

  if (!is.null(baseline)) {
    if (!baseline %in% models) {
      stop(sprintf("there are no results for the baseline \"%s\"; the models are %s",
                   baseline, paste(models, collapse = ", ")), call. = FALSE)
    }
    pairs <- lapply(setdiff(models, baseline), function(other) c(baseline, other))
  } else {
    pairs <- utils::combn(models, 2, simplify = FALSE)
  }

  comparisons <- length(pairs)
  pair_alpha <- alpha / comparisons

  rows <- lapply(pairs, function(pair) {
    both <- !is.na(scores[, pair[1]]) & !is.na(scores[, pair[2]])
    a <- scores[both, pair[1]]
    b <- scores[both, pair[2]]
    groups <- if (is.null(m$cluster)) NULL else m$cluster[both]
    d <- b - a
    n <- length(d)
    if (n < 2) {
      stop(sprintf("%s and %s answered fewer than two of the same questions", pair[1], pair[2]), call. = FALSE)
    }
    difference <- mean(d)
    se <- mean_se(d, groups)
    df <- if (is.null(groups)) n - 1 else length(unique(groups)) - 1
    critical <- stats::qt(1 - pair_alpha / 2, df)
    wins <- sum(d > 0)
    losses <- sum(d < 0)
    if (binary && is.null(groups)) {
      method <- "exact McNemar"
      p <- if (wins + losses == 0) 1 else stats::binom.test(wins, wins + losses, 0.5)$p.value
    } else {
      method <- if (is.null(groups)) "paired t" else "paired t, clustered"
      p <- if (is.na(se) || se == 0) {
        if (difference == 0) 1 else 0
      } else {
        2 * stats::pt(-abs(difference / se), df)
      }
    }
    detectable <- if (is.na(se)) NA_real_ else (critical + stats::qnorm(power)) * se
    data.frame(a = pair[1], b = pair[2], n = n, difference = difference, se = se,
               se_independent = mean_se(d),
               lower = difference - critical * se, upper = difference + critical * se,
               p = p, wins = wins, losses = losses, ties = n - wins - losses,
               detectable = detectable, method = method, stringsAsFactors = FALSE)
  })
  pair_table <- do.call(rbind, rows)
  pair_table$p_adjusted <- pmin(1, pair_table$p * comparisons)
  pair_table$verdict <- ifelse(
    pair_table$p_adjusted < alpha,
    ifelse(pair_table$difference > 0, paste(pair_table$b, "is better"), paste(pair_table$a, "is better")),
    "no clear difference")

  structure(list(models = model_table, pairs = pair_table, level = level, power = power,
                 comparisons = comparisons, cluster_name = cluster,
                 binary = binary, proportion = all(scores >= 0 & scores <= 1, na.rm = TRUE),
                 clustered = !is.null(m$cluster),
                 clusters = if (is.null(m$cluster)) NA_integer_ else length(unique(m$cluster)),
                 questions = nrow(scores)),
            class = "evalstats_comparison")
}

#' Questions needed to detect a difference between two models
#'
#' The number of paired questions an eval needs so that a real difference of
#' `delta` between two models is found with the given power. For pass/fail
#' scores give `base` (the score of the weaker model) and, if you know it,
#' `discordant` (how often the two models disagree; without it, the models are
#' assumed to fail independently, which asks for more questions than models
#' that tend to fail the same questions need). For other scores give `sd`, the
#' standard deviation of the per-question differences.
#'
#' @param delta The difference to detect, in score units (0.03 is 3 points on a
#'   0-1 scale).
#' @param base Score of the weaker model (pass/fail scores).
#' @param discordant Share of questions where the models disagree.
#' @param sd Standard deviation of per-question differences (other scores).
#' @param level Confidence level of the test.
#' @param power Chance of finding the difference if it is real.
#' @param design_effect Multiply by this for clustered questions (1 when every
#'   question stands alone).
#' @return The number of questions, rounded up.
#' @export
#' @examples
#' # A 3-point gain over a model that scores 80%:
#' examples_needed(0.03, base = 0.80)
#' # The same, for models that disagree on 10% of questions:
#' examples_needed(0.03, base = 0.80, discordant = 0.10)
examples_needed <- function(delta, base = NULL, discordant = NULL, sd = NULL,
                            level = 0.95, power = 0.8, design_effect = 1) {
  if (!is.numeric(delta) || length(delta) != 1 || delta == 0) stop("delta must be a non-zero number", call. = FALSE)
  delta <- abs(delta)
  z_a <- stats::qnorm(1 - (1 - level) / 2)
  z_b <- stats::qnorm(power)
  if (!is.null(sd)) {
    n <- ((z_a + z_b) * sd / delta)^2
  } else {
    if (is.null(discordant)) {
      if (is.null(base)) stop("give base (the weaker model's score), discordant, or sd", call. = FALSE)
      if (base < 0 || base + delta > 1) stop("base and base + delta must be between 0 and 1", call. = FALSE)
      better <- base + delta
      discordant <- base * (1 - better) + better * (1 - base)
    }
    if (discordant < delta) {
      stop("discordant must be at least delta: models can only differ where they disagree", call. = FALSE)
    }
    n <- (z_a * sqrt(discordant) + z_b * sqrt(discordant - delta^2))^2 / delta^2
  }
  ceiling(n * design_effect)
}
