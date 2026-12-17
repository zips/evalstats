# evalstats

[![CI](https://github.com/zips/evalstats/actions/workflows/ci.yml/badge.svg)](https://github.com/zips/evalstats/actions/workflows/ci.yml)

Model B scored 77.8% on your eval and model A scored 76.8%. Is B better, or is that noise? evalstats answers that for any eval where each model was scored on the same questions: it gives every score a confidence interval, compares models question by question, and says which differences are real.

```console
$ evalstats compare results.csv --cluster doc
3 models, 400 questions in 80 clusters, pass/fail scores

model                  n    score %   95% CI
gpt-6.1-terra        400       69.0   63.0 to 75.0
gpt-6.2-sol          400       76.8   71.5 to 82.0
claude-sonnet-5-5    400       77.8   72.7 to 82.8

Differences (second model minus first; intervals and p-values adjusted for 3 comparisons)
comparison                          difference   95% CI                     p   wins/losses/ties  verdict
gpt-6.2-sol vs gpt-6.1-terra          +7.8 pts   -0.5 to +16.0          0.074   79/48/273         no clear difference
claude-sonnet-5-5 vs gpt-6.1-terra    +8.8 pts   +0.6 to +16.9          0.031   79/44/277         claude-sonnet-5-5 is better
claude-sonnet-5-5 vs gpt-6.2-sol      +1.0 pts   -5.0 to +7.0           1.000   50/46/304         no clear difference

With 400 paired questions, differences smaller than about 8.1 points are hard to tell from noise (80% power).
Questions that share a doc are not independent: that makes these intervals 1.2x (scores) and 1.2x (differences) as wide as counting each question alone.
Test: paired t, clustered.
```

That is [the sample file](inst/extdata/sample-evals.csv): three models on 400 questions about 80 documents. Count the questions as if each stood alone, and gpt-6.2-sol looks clearly better than gpt-6.1-terra:

```
gpt-6.2-sol vs gpt-6.1-terra          +7.8 pts   +1.0 to +14.5          0.023   79/48/273         gpt-6.2-sol is better
```

But questions about the same document are not independent (a model that misreads a document tends to miss all its questions), so there is less evidence than 400 questions suggest. With `--cluster doc` the same gap is no longer clear. It is an easy adjustment to forget, and it decides the verdict here.

## What it does

- **Scores with error bars.** Wilson intervals for pass/fail scores, t intervals for numeric ones.
- **Paired comparisons.** Each pair of models is compared on the questions both answered, which is far more sensitive than comparing two overall scores: a hard question is hard for both. Pass/fail scores use the exact McNemar test on the questions where the models disagree; numeric scores (ratings, similarity, F1) use a paired t-test.
- **Clustered questions.** `--cluster` accounts for questions that come in groups: several questions per document, turns of one conversation, variations of one template.
- **Many models, honest verdicts.** With several comparisons, intervals and p-values are widened together (Bonferroni), so the verdict and the interval agree.
- **How small a difference your eval can see.** Every comparison ends with the smallest difference it could reliably detect, and `evalstats power` tells you how many questions you need for a smaller one.
- **A gate for CI.** `--baseline current --fail-if-worse` exits with 1 when a candidate model or prompt is clearly worse than the one in production.

## Install

In R (4.1 or newer), with no dependencies beyond base R:

```r
# install.packages("remotes")
remotes::install_github("zips/evalstats")
```

The command line comes with it. Add this to your shell profile:

```bash
alias evalstats="Rscript $(Rscript -e 'cat(system.file("bin", "evalstats", package = "evalstats"))')"
```

or run it from a clone without installing: `git clone https://github.com/zips/evalstats && Rscript evalstats/inst/bin/evalstats --help`.

## Your results file

One row per question and model (long), or one row per question with a column per model (wide). CSV, TSV, JSON Lines and JSON are read; JSON needs the `jsonlite` package.

```csv
id,model,score
q001,gpt-6.2-sol,1
q001,claude-sonnet-5-5,0
q002,gpt-6.2-sol,1
```

```csv
id,doc,gpt-6.2-sol,claude-sonnet-5-5
q001,doc001,1,0
q002,doc001,1,1
```

Scores can be numbers, `TRUE`/`FALSE`, or words such as `pass`/`fail` and `correct`/`incorrect`. Give a failed or skipped answer a score rather than leaving it empty. Other column names work with `--id`, `--model` and `--score`; in wide files, columns that are not scores (such as `doc` or a category) are left out.

## Commands

```bash
evalstats compare results.csv                         # every pair of models
evalstats compare results.csv --cluster doc           # questions grouped by document
evalstats compare results.csv --baseline gpt-6.2-sol  # each model against one
evalstats compare results.jsonl --id task_id --model system --score passed --json

evalstats compare results.csv --baseline prod-prompt --fail-if-worse   # exit 1 on a regression

evalstats power --delta 0.03 --base 0.80          # questions needed to see a 3-point gain over 80%
evalstats power --delta 0.03 --base 0.80 --discordant 0.12
evalstats power results.csv --delta 0.02 --cluster doc   # estimated from your own results
```

`power` without `--discordant` assumes the two models fail independently, which overestimates what you need: models usually fail on many of the same questions. If you have results already, `power FILE` measures that for you.

## In R

```r
library(evalstats)
results <- read_results("results.csv")
comparison <- compare_models(results, cluster = "doc")
comparison                 # the summary above
comparison$pairs           # a data frame: difference, lower, upper, p, p_adjusted, verdict, ...
examples_needed(0.03, base = 0.80, discordant = 0.12)
```

## Notes

- Clustered standard errors sum each cluster's deviations, with the usual G/(G-1) correction, and use G - 1 degrees of freedom. With one question per cluster they equal the ordinary standard error.
- The intervals for pass/fail differences use the paired standard error and the t distribution; the p-value is the exact McNemar test. Near the 5% line the two can disagree slightly.
- A "clear" difference can still be too small to matter, and "no clear difference" does not mean the models are the same: check the interval and the smallest detectable difference.

## Develop

```bash
R CMD build . && R CMD check evalstats_*.tar.gz    # or devtools::check()
```

The tests check the numbers against R's own `prop.test`, `binom.test`, `t.test` and `power.t.test`. CI runs `R CMD check` on Linux (current and previous R) and Windows.

MIT licensed.
