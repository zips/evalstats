# The command line.

cli_usage <- "Usage: evalstats COMMAND [options]

Tells you whether one model really beats another on your eval, or whether the
difference is noise.

  compare FILE         compare models scored on the same questions
    --id COL             the question column (id)
    --model COL          the model column, for long data (model)
    --score COL          the score column, for long data (score)
    --wide               one row per question and one score column per model
                         (assumed when there are no model and score columns)
    --cluster COL        questions in the same group (document, conversation,
                         template) are not independent; account for that
    --baseline MODEL     compare every model to this one, not all pairs
    --fail-if-worse      with --baseline: exit 1 if a model is clearly worse
    --level 0.95         confidence level
    --json               print JSON

  power                how many questions an eval needs
    --delta D            the difference to detect, e.g. 0.03 for 3 points
    --base P             the weaker model's score (pass/fail), e.g. 0.8
    --discordant P       how often the two models disagree, if known
    --sd S               sd of per-question differences (numeric scores)
    --power 0.8          chance of finding a real difference
    --design-effect K    multiply for clustered questions

  power FILE --delta D  the same, estimated from the first two models in FILE

FILE is CSV, TSV, JSON Lines or JSON; - reads CSV from standard input.
Scores are numbers, or TRUE/FALSE, pass/fail, correct/incorrect.
"

parse_cli <- function(args) {
  flags <- c("wide", "fail-if-worse", "json", "help")
  valued <- c("id", "model", "score", "cluster", "baseline", "level", "delta", "base",
              "discordant", "sd", "power", "design-effect")
  options <- list(positional = character())
  i <- 1
  while (i <= length(args)) {
    arg <- args[i]
    if (arg %in% c("-h", "--help")) {
      options$help <- TRUE
    } else if (startsWith(arg, "--")) {
      name <- substring(arg, 3)
      value <- NULL
      if (grepl("=", name, fixed = TRUE)) {
        value <- sub("^[^=]*=", "", name)
        name <- sub("=.*$", "", name)
      }
      if (name %in% flags) {
        options[[name]] <- TRUE
      } else if (name %in% valued) {
        if (is.null(value)) {
          if (i == length(args)) stop(sprintf("--%s needs a value", name), call. = FALSE)
          i <- i + 1
          value <- args[i]
        }
        options[[name]] <- value
      } else {
        stop(sprintf("unknown option %s (see evalstats --help)", arg), call. = FALSE)
      }
    } else {
      options$positional <- c(options$positional, arg)
    }
    i <- i + 1
  }
  options
}

number_option <- function(options, name, default = NULL, low = -Inf, high = Inf) {
  value <- options[[name]]
  if (is.null(value)) return(default)
  number <- suppressWarnings(as.numeric(value))
  if (is.na(number) || number < low || number > high) {
    stop(sprintf("--%s must be a number%s", name,
                 if (is.finite(low) && is.finite(high)) sprintf(" from %g to %g", low, high) else ""), call. = FALSE)
  }
  number
}

#' Run the evalstats command line
#'
#' Used by the `evalstats` script in the package's `bin` folder. From a shell:
#' `Rscript -e 'quit(status = evalstats::main())' compare results.csv`.
#'
#' @param args Command-line arguments.
#' @return The exit status: 0 for success, 1 when `--fail-if-worse` finds a
#'   worse model, 2 for a usage error.
#' @export
main <- function(args = commandArgs(trailingOnly = TRUE)) {
  status <- tryCatch(run_cli(args), error = function(e) {
    message("evalstats: ", conditionMessage(e))
    2L
  })
  invisible(status)
}

run_cli <- function(args) {
  if (length(args) == 0 || args[1] %in% c("-h", "--help", "help")) {
    cat(cli_usage)
    return(if (length(args) == 0) 2L else 0L)
  }
  if (args[1] %in% c("--version", "version")) {
    cat("evalstats", as.character(evalstats_version()), "\n")
    return(0L)
  }
  command <- args[1]
  options <- parse_cli(args[-1])
  if (isTRUE(options$help)) {
    cat(cli_usage)
    return(0L)
  }
  if (length(options$positional) > 1) stop("give one file", call. = FALSE)
  file <- if (length(options$positional) == 1) options$positional else NULL
  level <- number_option(options, "level", 0.95, 0.5, 0.9999)
  power <- number_option(options, "power", 0.8, 0.05, 0.9999)

  if (command == "compare") {
    if (is.null(file)) stop("give the results file to compare", call. = FALSE)
    comparison <- compare_models(
      read_results(file),
      id = options$id %||% "id", model = options$model %||% "model", score = options$score %||% "score",
      cluster = options$cluster, wide = if (isTRUE(options$wide)) TRUE else NA,
      baseline = options$baseline, level = level, power = power)
    if (isTRUE(options$json)) {
      cat(to_json(list(level = comparison$level, binary = comparison$binary, questions = comparison$questions,
                       clusters = comparison$clusters, models = comparison$models, pairs = comparison$pairs)), "\n", sep = "")
    } else {
      print(comparison)
    }
    if (isTRUE(options$`fail-if-worse`)) {
      if (is.null(options$baseline)) stop("--fail-if-worse needs --baseline", call. = FALSE)
      worse <- comparison$pairs$p_adjusted < 1 - level & comparison$pairs$difference < 0
      if (any(worse)) {
        message(sprintf("evalstats: clearly worse than %s: %s", options$baseline,
                        paste(comparison$pairs$b[worse], collapse = ", ")))
        return(1L)
      }
    }
    return(0L)
  }

  if (command == "power") {
    delta <- number_option(options, "delta")
    if (is.null(delta)) stop("give --delta, the difference to detect (0.03 for 3 points)", call. = FALSE)
    effect <- number_option(options, "design-effect", 1, 1, Inf)
    if (!is.null(file)) {
      comparison <- compare_models(
        read_results(file),
        id = options$id %||% "id", model = options$model %||% "model", score = options$score %||% "score",
        cluster = options$cluster, wide = if (isTRUE(options$wide)) TRUE else NA, level = level, power = power)
      pair <- comparison$pairs[1, ]
      spread <- pair$se * sqrt(pair$n)
      n <- examples_needed(delta, sd = spread, level = level, power = power, design_effect = effect)
      cat(sprintf("%s vs %s: per-question differences vary with sd %.3f%s.\n", pair$b, pair$a, spread,
                  if (comparison$clustered) " (clusters included)" else ""))
    } else {
      n <- examples_needed(delta, base = number_option(options, "base", NULL, 0, 1),
                           discordant = number_option(options, "discordant", NULL, 0, 1),
                           sd = number_option(options, "sd", NULL, 0, Inf),
                           level = level, power = power, design_effect = effect)
    }
    cat(sprintf("To detect a difference of %s with %g%% power at %g%% confidence: about %s questions.\n",
                format(delta), 100 * power, 100 * level, format(n, big.mark = ",")))
    return(0L)
  }
  stop(sprintf("unknown command %s (see evalstats --help)", command), call. = FALSE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

evalstats_version <- function() {
  tryCatch(utils::packageVersion("evalstats"), error = function(e) "0.1.0")
}
