# Interactive site

A Quarto website version of the v5 explorer. It reads the tables in `data/corrected_20261222`, which are the v4 and v5 tables with the elastic net from the [longer penalty search](../penalty/README.md). The original page in `data/v5_20261221` is untouched and still shows the first search.

| To change | Edit |
|---|---|
| Any text, including sentences with changing numbers | `index.qmd`, `conditional.qmd`, `methods.qmd` |
| Chart colours, names of the models and nouns | `defaults.R` |
| Theme, navigation, footer | `_quarto.yml` |
| Spacing and other styling | `styles.scss` |
| Table headings and how the charts behave | `js/` |

Words in `{braces}` are filled in by the charts. They can be moved or left out. A misspelt one stays visible on the page. Sentences that only appear in some states are at the end of each page, in a block that starts `::: {.messages}`.

## Preview and build

`quarto run site/preview.ts` opens the site and refreshes it a few seconds after you save. Stop it with Ctrl+C.

`Rscript site/render.R` builds the finished site into `docs/`. Use these two scripts rather than `quarto preview site` and `quarto render site`. Inside Dropbox those fail at random with "being used by another process", because Dropbox locks files while Quarto is replacing them. `quarto preview` also renders a page again on every click, which can cancel the click.

New results: `prepare.R` picks up changed CSVs by itself. For a new dated folder, change the paths at the top of that file.

## Putting it online

Not switched on yet. Commit `site/` and `docs/`, push, then choose `master` and `/docs` under Settings > Pages on GitHub, the same arrangement as GPTDemocracyIndex.
