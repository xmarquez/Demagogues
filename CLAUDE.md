# The Vector Space of Democracy

## What this project is for

A distant-reading history of the concept of *democracy* in English-language books since 1700, using HathiTrust page-level
word counts (Extracted Features). The repository is called Demagogues for historical reasons.

The argument is methodological as well as historical: **each predictive model is a "reader" of the corpus**. Hide the word
*democracy* on a page and ask a classifier to tell from the remaining words that it was there. The words it relies on show
what company the concept keeps in that decade. Different kinds of model have different biases, so they give different,
more or less plausible, interpretations. Comparing readers, decades and neighbouring concepts (*liberty*, *freedom*) shows
how the concept's associations change, how varied they are, and when they were new.

The interest is mainly in the **weights and what they say about the concept**. Predictive performance is evidence that a
reader is worth listening to. It is not the goal, and a small gain in score is rarely worth a less interpretable result.

**Intended end product:** a paper, its appendices and a set of interactive displays, published together as a website on
GitHub. The paper is in progress. Which displays to include is still open.

## Where to find things out

- `notes/GUIDE.md`: the plain-language account of the studies, current findings and known problems. **Start here.**
- `notes/README.md`: the author's notebook, for exact definitions, samples, settings and seeds.
- `DEMOCRACY_V*.md`, `PILOT.md`, `CONFIRMATION.md`, `STABILITY.md`: one report per study. Each study folder has its own
  README with the steps to reproduce it.
- `HPC.md`: the Rāpoi cluster runbook. `config/README.md`: pipeline settings. `site/README.md`: editing the website.
- `IMPROVEMENT_PLAN.md`: the July 2026 code review and its progress log. Useful for why things are as they are, but its
  status markers are dated.

Take current numbers and findings from these files, not from memory or from the paper draft.

## Two bodies of work that don't feed each other

1. **The `targets` pipeline** (`_targets.R`, `object_parameters.R`, `R/`, `config/`). It produced the paper draft's figures
   and tables. A run is chosen with the `TARGET_RUN` environment variable, which names a file in `config/runs/`.
2. **The standalone studies** (`pilot/`, `confirm/`, `stability/`, the `v*/` folders, `penalty/`). These have a stricter
   design (books kept apart across training, tuning and test) and mostly run as scripts on the cluster. They supply the
   website. Running the pipeline does not recreate them.

They share some functions in `R/` and settings in `cluster_resources.R`, so a change there can affect both.

**The paper has not caught up with the standalone studies.** Its text and figures describe the earlier design. Don't mix
numbers from the two, and don't edit the paper's claims to match new results unless asked.

The pipeline also holds side projects on *authority*, *authoritarianism* and *legitimacy*, including JSTOR, Marx/Engels and
Latin corpora. They belong to different papers. Leave them alone unless the task is about them.

## Interpreting results

These are easy to get wrong, in code, captions and prose alike:

- The outcome is whether the **word** occurs on a page. It doesn't show which meaning was intended or whether the author
  approved.
- The books are those a search for the word returned. They are not a sample of all English books, and genre, place,
  scanning quality and library collecting all shift over time. Those are rival explanations for any trend.
- Average precision depends on how common the word is. Compare models within a decade. Don't read its movement over time
  as conceptual change.
- Weights mean different things in different models. In particular, XGBoost's importance has no sign, so a high-ranking
  word may point to the *absence* of the target.
- Dropping out of a top-words list is not the same as becoming rare, or having no weight.
- Page counts have no word order, so set phrases ("degrees of freedom") can pass for conceptual associations.
- Early decades have few books. Treat them as tentative.
- The spread across repeated training samples is not a confidence interval.

## Rules for the analysis

- Keep all volumes with the same bibliographic record on one side of any train/tune/test split.
- Choose vocabulary, word weighting and tuning settings without looking at the test books.
- After any tuning search, check whether the best value was the last one tried. A search that stopped too early once
  overturned a published finding.
- Hide the target word under every part of speech, and say whether related forms (*democra-*) were also removed.
- Treat finished studies as frozen. Put a new or corrected analysis in a new folder with a new dated output folder, and
  never overwrite old results or run directories. When a finding changes, say so in the reports that stated it.
- Say plainly when a check was exploratory or reused test books.

## Data and privacy

- The GitHub repository is public. HathiTrust volume IDs and book lists may be published: the works and their catalogue
  are public. Keep page-level data and private paths out of `data/`, `docs/` and the website. Those stay in `exports/`,
  which git ignores.
- `exports/` and the cluster's scratch space hold inputs that git does not track and that may not be recoverable. Scratch
  is temporary. Don't delete or tidy either without asking.
- The raw corpus is outside the project, at the location given by `RESEARCH_DATA_ROOT` (default in `_targets.R`).

## Working here

- **Don't run the full pipeline, render the paper, or submit or cancel cluster jobs unless asked.** They are slow, and
  can overwrite results and figures. Use `targets::tar_manifest()` to check target names. For a small trial, set
  `TARGET_RUN=auth_glmnet_40` and `TARGET_PROFILE=explore`.
- Read results with an explicit store, such as `targets::tar_read(x, store = here::here("_targets"))`.
- Many pipeline targets use `error = "null"`, so a run can finish with failures inside it. Check for `NULL` results and
  `targets::tar_meta(fields = error)`.
- Shared functions: `Rscript -e "testthat::test_dir('tests/testthat')"`. The standalone studies have their own `test.R`
  or `check.R`, run from the project root. This is not a package, so there is no `devtools` workflow.
- Give each function in `R/` a roxygen2 block, with the columns or document variables it expects.
- **Website:** edit `site/`, never `docs/`. Preview with `quarto run site/preview.ts` and build with `Rscript site/render.R`,
  because Dropbox locks files and breaks a direct `quarto preview` or `quarto render`.
- Files marked as generated, such as `Paper/graph_appendix.rmd` and the `Paper/*graphs_*.qmd` reports, are rewritten by the
  pipeline. Change the code that writes them (`R/code_generation.R` and the corpus-specific files in `R/`).
- `renv.lock` defines the cluster's container, and pushing a change to it triggers a rebuild. Don't call
  `renv::snapshot(packages = ...)`: it once replaced the whole lockfile with a partial one.
- **Cluster:** needs the VUW VPN off campus. `slurm/deploy.ps1` is only for the `targets` pipeline, and only from clean work
  pushed to `master`. Never deploy while a pipeline job is running. All resource settings live in `cluster_resources.R`.
  Usage is monitored, so test one task first, request CPU and memory close to what it used, and check again afterwards.
  Don't replace scripts on scratch while jobs are using them.
- More than one session or agent may be working in this folder. Check `git status` first, don't revert or tidy changes you
  didn't make, and stage files by name.
