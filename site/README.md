# Interactive site

A Quarto website version of the v5 explorer and the v6 shared-books pilot. The original pages in `data/v5_20261221` and `data/v6_20261222` are untouched, and this site reads the same CSVs (plus the conditional results in `data/v4_20261221`).

| To change | Edit |
|---|---|
| Any text, including sentences with changing numbers | `index.qmd`, `conditional.qmd`, `shared-books.qmd`, `methods.qmd` |
| Chart colours, names of the models and nouns | `defaults.R` |
| Theme, navigation, footer | `_quarto.yml` |
| Spacing and other styling | `styles.scss` |
| Table headings and how the charts behave | `js/` |

Words in `{braces}` are filled in by the charts. They can be moved or left out. A misspelt one stays visible on the page. Sentences that only appear in some states are at the end of each page, in a block that starts `::: {.messages}`.

## Preview and build

`quarto preview site` shows edits as you save. Warnings that a file "is being used by another process" are harmless here.

`Rscript site/render.R` builds the finished site into `docs/`. Use it rather than `quarto render site`, which often fails with that same message inside Dropbox.

New results: `prepare.R` picks up changed CSVs by itself. For a new dated folder, change the paths at the top of that file.

## Putting it online

Not switched on yet. Commit `site/` and `docs/`, push, then choose `master` and `/docs` under Settings > Pages on GitHub, the same arrangement as GPTDemocracyIndex.
