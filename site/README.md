# Interactive site

The Quarto website combines the v5 explorer and the v6 shared-books study. It reads the corrected tables in `data/corrected_20261222`, including the v4 and v5 elastic nets from the [longer penalty search](../penalty/README.md). The *-isms* come from `data/isms_20261222`, made by `isms/tables.R`. The original page in `data/v5_20261221` is untouched and still shows the first search.

| To change | Edit |
|---|---|
| Any text, including sentences with changing numbers | `index.qmd`, `shared-books.qmd`, `conditional.qmd`, `methods.qmd` |
| Chart colours, names of the models and nouns | `defaults.R` |
| Theme, navigation, footer | `_quarto.yml` |
| Spacing and other styling | `styles.scss` |
| Table headings and how the charts behave | `js/` |

Words in `{braces}` are filled in by the charts. They can be moved or left out. A misspelt one stays visible on the page. Sentences that only appear in some states are at the end of each page, in a block that starts `::: {.messages}`.

## Preview and build

`quarto run site/preview.ts` opens the site and refreshes it a few seconds after you save. Stop it with Ctrl+C.

`Rscript site/render.R` builds the finished site into `docs/`. Use these two scripts rather than `quarto preview site` and `quarto render site`. Inside Dropbox those fail at random with "being used by another process", because Dropbox locks files while Quarto is replacing them. `quarto preview` also renders a page again on every click, which can cancel the click.

The Shared books page uses only the design counts from `data/v6_20261222/design.csv`. Model scores, weights and lists come from the [75-penalty refit](../data/corrected_20261222/v6/). The build checks the top-50 intersections against every reported mean. The original standalone pilot remains a historical snapshot.

`prepare.R` picks up changed CSVs by itself. For a new dated folder, change the paths in that file.

After rendering, run `node tests/shared-books.js` from the project root to check the generated templates and scripts for all 324 control combinations and both chart selections.

## Putting it online

Not switched on yet. Commit `site/` and `docs/`, push, then choose `master` and `/docs` under Settings > Pages on GitHub, the same arrangement as GPTDemocracyIndex.
