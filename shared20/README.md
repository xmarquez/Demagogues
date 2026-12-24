# Shared books, 1820–2019

See the [findings and limitations](../SHARED20.md) and the [interactive page](../docs/shared-books.html).

The [frozen design](protocol.md) governs this extension to the [six-decade pilot](../v6/README.md). The pre-fit copy on Rāpoi has SHA-256 `e977a3ef360a814e1369dabdf686c43347ffec6e0c669f52992ae2f419599ed1` with LF line endings. The dates below refer to the run that started on 22 December 2026 NZDT. The independent reader, conditional and clustering studies have their own designs.

## Inputs

Use the original v5 catalogue, the frozen democracy and v5 liberty and freedom search lists, the pilot design and packed pages, the pilot's corrected refits and the same EF 2020.03 release. Do not replace the searches with a new search or a different EF release. Preserve the inputs on scratch. Private working files and archives belong only under `exports/shared20-20261222/` locally. The site reads aggregate tables from `data/shared20_20261222/`.

The protocol fixes a comparison of nine new early decades and five new late decades. The sample always uses bibliographic records for assignment, then one eligible volume per record per draw. Volumes of one record can differ between draws. A model can score fewer volumes than were selected if a volume contains no qualifying pages. The pilot is preserved separately. The overlap and training stability diagnostics do not treat five training draws as independent evidence.

## Rāpoi run

Use a fresh directory for a repeat. The December directory was `shared20-20261222` under the user's scratch directory. Never submit against the finished directory.

1. Generate `shared20/resources.tsv` locally with `Rscript shared20/schedule.R`. Copy the shared20 scripts and protocol to the fresh directory, preserving LF in shell scripts. The design, extraction and fit settings are taken from `shared20_resources()` in `cluster_resources.R`. The array limit applies per submission. The settings reserve two CPUs per task.
2. Create private `logs`, `state`, `checks`, `design` and `results` directories. Link `pilot`, `old`, `source` and `cache` to the frozen v6 pilot, v5 readers, original worksets and shared EF cache respectively. Link each pilot year under `design/` and its files under `checks/` to the originals. Copy `v6/{fit,shared,refit}.R` and `penalty/common.R` from the refit and `v6/{design,pages}.py` from the pilot. Record hashes with `sha256sum shared20/protocol.md v6/* penalty/common.R > state/frozen.sha256`.
3. Run `bash shared20/submit.sh pilot 4,42` for an early and a late probe, followed by `bash shared20/submit.sh pilot 0-3,5-41,43-44`. The 45 paired tasks fit all three nouns with a single vocabulary excluding the union of the three word families. The original v6 models are read only. Run `./shared20/fetch.ps1 pilot` locally, followed by `Rscript shared20/report.R pilot`. The technical checks must pass before fitting additional decades. The baseline mode checks the prior 1,080 fits without requiring the stricter models.
4. `bash shared20/submit.sh design` runs the archived selector, reserving all pilot records first. Save the frozen plans before any substitution or resampling. The December transfer on the original host failed after the selection succeeded. The design archive was collected at that point with `./shared20/fetch.ps1 design`. [Transfer notes](../HTRC_TRANSFER.md) give the alternate host. The single stream started by `bash shared20/recover.sh submit` checked 12 archived files and transferred the original 27,427 missing volumes. It has a guard for this exact manifest size. The mirror was used only in the recovery process.
5. To work from the **archived design**, restore its original `state/missing.tsv` as well as the membership files. The two waves are a scheduling convenience. `bash shared20/view.sh complete` selects every complete sample, and `bash shared20/view.sh recovered` selects the remaining ten union samples after transfer. Both retain the order, shard assignments and roles of the original designs. `python3 -B shared20/check_views.py` verifies all 328,440 memberships. No results from the two waves have the same sample and decade.
6. Use `bash shared20/view_submit.sh VIEW STAGE ARRAY [DEPENDENCY]` for each row below. Finish extraction before packing and packing before fitting in each view. With Slurm dependencies, pass all prerequisite array job IDs joined by colons. Each task has two workers. The recovered wave used `LIMIT=16` for extraction while the other fits were active. The complete fit array was staggered in the order shown. Verify live load and other projects before choosing concurrency for any repeat.

| View | Extraction | Packing | Fits |
|---|---|---|---|
| complete | `0,1` then `2-211` | `0-6` | `0,72` then `1-9`, `10-32`, `33-55`, `56-71,73-79` |
| recovered | `0-151` | `0-4` | `0-24` |

The complete view includes both democracy-based samples for every new decade and all three samples for the 1850s, 1870s, 1880s and 1890s. These are the original samples from the selector, including the same pages in each training draw. Some volumes are extracted twice in the two views. Each path leads to the same retained pages, because the background sampling seed depends only on the volume identifier.

## Auditing and interpretation

`usage.py` queries only IDs from the run's own job ledger. It counts unsuccessful jobs and computes efficiency from total used CPU time divided by allocated CPU time. MaxRSS is sampled, so it can miss short-lived peaks.

Run `./shared20/fetch.ps1 verified` for the transfer and scheduling records, and `./shared20/fetch.ps1 extended` for the 210 draw files of 12 fits each, 210 sets of three stricter models and 42 test-page records. The archives contain private identifiers. Each bundle is checksummed and unpacked without replacing previous extractions.

The output of `verified.sh` is an interim snapshot. After all jobs have ended, run `python3 shared20/usage.py` in the Rāpoi run directory. Save its standard output locally as `exports/shared20-20261222/accounting.csv` in UTF-8. Keep standard error separate. The failed first transfer should appear in the accounting alongside the successful recovery. The audit reads this final file.

Run `Rscript shared20/report.R full` from the project root. It needs the private archives for this study and v6 and the frozen lists from the original worksets and v5. The main checks are as follows.

- `audit.R` reconstructs search membership and roles, checks against the earlier catalogue records and verifies the transfer manifest.
- `report.R` checks the selected calibration steps, test-page denominators, the pair and transfer subsets, hidden spellings, convergence and rankings.
- `compare.R` aligns positive coefficient shares by spelling across draws, reproduces the existing within-draw results, and calculates between-draw and within-noun comparisons. Divergence uses base-two logarithms. A positive signed gap favours freedom for every metric.
- `tables.R` checks the original corrected pilot tables, emits the aggregates and gives the new-decade contrasts and leave-one-decade-out ranges. These ranges measure sensitivity to the choice of decade. They are not confidence intervals.

For the interactive comparison, use `Rscript site/render.R` and `node tests/shared-books.js` from the project root. The [site editing instructions](../site/README.md) describe the Quarto sources.
