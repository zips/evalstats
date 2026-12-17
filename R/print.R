# Text and JSON output.

format_value <- function(x, proportion, signed = FALSE) {
  if (is.na(x)) return("-")
  if (proportion) {
    text <- sprintf(if (signed) "%+.1f" else "%.1f", 100 * x)
    return(text)
  }
  digits <- if (abs(x) >= 100) 0 else if (abs(x) >= 10) 1 else 3
  sprintf(if (signed) paste0("%+.", digits, "f") else paste0("%.", digits, "f"), x)
}

format_p <- function(p) {
  if (is.na(p)) return("-")
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}

pad <- function(x, width, right = FALSE) {
  x <- as.character(x)
  if (right) formatC(x, width = width) else formatC(x, width = -width)
}

#' @export
format.evalstats_comparison <- function(x, ...) {
  prop <- x$proportion
  unit <- if (prop) "pts" else ""
  out <- character()
  kind <- if (x$binary) "pass/fail scores" else if (prop) "scores from 0 to 1" else "numeric scores"
  cluster_note <- if (x$clustered) sprintf(" in %d clusters", x$clusters) else ""
  out <- c(out, sprintf("%d models, %d questions%s, %s", nrow(x$models), x$questions, cluster_note, kind), "")

  level <- sprintf("%g%% CI", 100 * x$level)
  models <- x$models
  w <- max(nchar(c("model", models$model)))
  out <- c(out, paste(pad("model", w), pad("n", 6, TRUE), pad(if (prop) "score %" else "score", 10, TRUE),
                      " ", level))
  for (i in seq_len(nrow(models))) {
    r <- models[i, ]
    ci <- if (is.na(r$lower)) "-" else sprintf("%s to %s", format_value(r$lower, prop), format_value(r$upper, prop))
    out <- c(out, paste(pad(r$model, w), pad(r$n, 6, TRUE), pad(format_value(r$mean, prop), 10, TRUE), " ", ci))
  }

  pairs <- x$pairs
  adjusted <- nrow(pairs) > 1
  out <- c(out, "", sprintf("Differences (second model minus first%s)",
                            if (adjusted) sprintf("; intervals and p-values adjusted for %d comparisons", nrow(pairs)) else ""))
  labels <- sprintf("%s vs %s", pairs$b, pairs$a)
  wl <- max(nchar(c("comparison", labels)))
  out <- c(out, paste(pad("comparison", wl), pad("difference", 11, TRUE), " ", pad(level, 20),
                      pad("p", 7, TRUE), " ", pad("wins/losses/ties", 17), "verdict"))
  for (i in seq_len(nrow(pairs))) {
    r <- pairs[i, ]
    diff <- paste(format_value(r$difference, prop, TRUE), unit)
    ci <- sprintf("%s to %s", format_value(r$lower, prop, TRUE), format_value(r$upper, prop, TRUE))
    record <- sprintf("%d/%d/%d", r$wins, r$losses, r$ties)
    out <- c(out, paste(pad(labels[i], wl), pad(trimws(diff), 11, TRUE), " ", pad(ci, 20),
                        pad(format_p(r$p_adjusted), 7, TRUE), " ", pad(record, 17), r$verdict))
  }

  smallest <- pairs[which.min(pairs$detectable), ]
  if (nrow(smallest) == 1 && !is.na(smallest$detectable)) {
    out <- c(out, "", sprintf(
      "With %d paired questions, differences smaller than about %s%s are hard to tell from noise (%g%% power).",
      smallest$n, format_value(smallest$detectable, prop), if (prop) " points" else "", 100 * x$power))
  }
  if (x$clustered) {
    scores_wider <- stats::median(models$se / models$se_independent, na.rm = TRUE)
    pairs_wider <- stats::median(pairs$se / pairs$se_independent, na.rm = TRUE)
    if (is.finite(scores_wider) && is.finite(pairs_wider) && max(scores_wider, pairs_wider) >= 1.1) {
      out <- c(out, sprintf(
        "Questions that share a %s are not independent: that makes these intervals %.1fx (scores) and %.1fx (differences) as wide as counting each question alone.",
        x$cluster_name, scores_wider, pairs_wider))
    }
  }
  out <- c(out, sprintf("Test: %s.", paste(unique(pairs$method), collapse = "; ")))
  out
}

#' @export
print.evalstats_comparison <- function(x, ...) {
  writeLines(format(x, ...))
  invisible(x)
}

#' Write a value as JSON
#'
#' A small writer for named lists, data frames (as arrays of records),
#' character, numeric and logical values, so JSON output needs no package.
#'
#' @param x The value.
#' @return A string.
#' @keywords internal
to_json <- function(x) {
  quote <- function(s) {
    s <- gsub("\\\\", "\\\\\\\\", s)
    s <- gsub("\"", "\\\\\"", s)
    s <- gsub("\n", "\\\\n", s)
    s <- gsub("\t", "\\\\t", s)
    paste0("\"", s, "\"")
  }
  scalar <- function(v) {
    if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) return("null")
    if (is.logical(v)) return(if (v) "true" else "false")
    if (is.numeric(v)) {
      if (!is.finite(v)) return("null")
      return(if (v == round(v) && abs(v) < 1e15) format(v, scientific = FALSE) else trimws(formatC(v, digits = 10, format = "g")))
    }
    quote(as.character(v))
  }
  if (is.data.frame(x)) {
    records <- vapply(seq_len(nrow(x)), function(i) to_json(as.list(x[i, , drop = FALSE])), "")
    return(paste0("[", paste(records, collapse = ","), "]"))
  }
  if (is.list(x)) {
    parts <- vapply(names(x), function(k) paste0(quote(k), ":", to_json(x[[k]])), "")
    return(paste0("{", paste(parts, collapse = ","), "}"))
  }
  if (length(x) > 1) return(paste0("[", paste(vapply(x, scalar, ""), collapse = ","), "]"))
  scalar(x)
}
