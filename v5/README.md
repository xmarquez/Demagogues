# Liberty and freedom as prediction targets

[Three-workset explorer](../data/v5_20261221/index.html) · [Democracy edition](../data/v4_20261221/index.html) · [Author's notebook](../notes/README.md)

## Scope

The four-reader tab predicts the selected noun on pages from **its own** English HTRC workset. Choosing another target changes both the label and the volumes. Each target has its own test pages. The other two nouns are initially pinned for comparison and can enter the predictors. Searching for a word in the map never changes the label. The conditional tab retains the democracy experiment.

For a within-decade comparison of readers, hold the outcome fixed. For a cross-target comparison, inspect the test prevalence, sampling frame and cap together. The same volume can appear in more than one workset, even in different roles. The pooled evidence does not support a paired cross-target test. A matched union-of-books study would be a separate design.

## Evidence and model settings

- The source run is `concept-worksets-20261220`. Its Solr collector stopped after four export errors. [collect_two.py](collect_two.py) uses complete archived exports, indexes the same frozen 2023 catalogue by HTID and bibliographic key, and can recover missing slices using the same Solr expression. [local.R](local.R) runs a serial queue on the local computer when latency would waste cluster CPUs. Use a single active collector for a given slice. Check for a clean terminal EOF, no exceptions, distinct volume IDs and positive counts before accepting a table. JSON marked partial is never a model input. The 13-term cache is independent.
- [design.py](design.py) freezes each new group of available worksets. Use the same catalogue eligibility tests, bibliographic separation, calibration and test quotas, cap grid and five draws as in the [democracy design](../notes/README.md). There are no inherited stability anchors for the two new terms. Group order matters. Reserve all previously **selected** bibliographic keys of that target, then process new decades in ascending order within the group. The remaining sorted keys are shuffled with Python seed `concept-20261221-TERM-YEAR`. Reserve up to 200 test and 120 calibration keys, then use at most 80% of the remaining keys rounded down to an allowed cap up to 3,000. Pick one volume per key per draw. Distinct draws can use different volumes. Use the frozen TSVs for replication. These are independent draws within a target's available pool only in the sense of repetition, with overlapping membership and shared holdouts.
- The design checks selected paths on scratch and requests missing files from the March 2020 EF release using [files.py](../worksets/files.py), one bounded rsync batch at a time per group. Newly transferred bzip2 streams and embedded IDs are checked before no-clobber publication. Every selected volume is read and its ID checked during extraction. A failed transfer or extraction stops that group. There is no substitution of readily cached books.
- [extract.py](extract.py) calls [the shared reader](../pilot/extract.py) with the target spelling. English page, at least three sentences, body only, lowercased exact noun tagged NN, NNP or NNS. *Liberties* and *freedoms* alone do not count. Strip the spelling under all tags, leave relatives visible. Keep alphabetic noun, adjective and verb features of two or more letters. Use all positives and up to three negatives per positive in each training volume. Drop featureless rows. Preserve observed calibration and test balance after filtering. The matrix format is unchanged.
- [run.R](run.R) checks row counts and assignments, orders up to 30,000 predictors by training token counts and excludes the target. It uses the [v4 linear fits](../v4/linear.R), [v4 trees](../v4/tree.R), [v3 evaluation wrapper](../v3/methods.R) and [v2 calibration functions](../v2/model.R). The archive version of democracy used an intermediate 60,000-column ordering followed by the same 30,000 cap. No v3 hyperparameter search was repeated on these terms. Elastic net reselects lambda and trees reselect stopping round on each draw's calibration scores. The calibration sample also determines F1 cutoff and probability correction.
- [report.R](report.R) produces the new tables, reusing [v4 ranking](../v4/rank.R). Linear readers show positive mass. Tree gain can work in either direction. A gap in the historical series means the workset has no published fit. A blank word cell in a fitted decade means zero appearances in the five top-50 lists. The CSV download follows the distinction.

### Transfer audit for the December run

The selection for group e was frozen when f started. Both transfers then appended to the same NFS log, which lost entries. The job-specific counts and per-volume integrity checks were independent of this file. The original log remains on scratch for diagnosis. The corrected code records missing IDs before publication and uses one transfer log per group.

[reconcile.py](reconcile.py) reads the original cache and selection files. It uses each group's UTC transfer window and the new local copy's modification time to identify additions, checks the group count against its original log and recomputes size and SHA-256. This reconstruction is specific to the unchanged original cache. [reconcile.sh](reconcile.sh) runs the checks as a three-task Slurm array. [ledger.sh](ledger.sh) saves the five verified ledgers and the transfer logs in a separate archive. All 127,654 surviving complete entries matched. Eight fragmentary lines were discarded. For the other 21,076 volumes the replacement hashes are a new baseline, without an independent original digest for comparison. The full ledger covers 148,730 distinct volumes and 24,341,064,477 bytes.

Fetch `ledger` as well as groups `a` through `f` before running `Rscript v5/audit.R final`. This last check ties the reconstructed IDs to the selected books in each group and verifies every archived workset and cross-target overlap.

## Changing the site

The shared inputs are [v4/page.html.in](../v4/page.html.in), [v4/site.css](../v4/site.css), [v4/site.js](../v4/site.js) and [v4/view.R](../v4/view.R). Open **Compare the three worksets** for scores at a fixed decade and a six-row map of reciprocal top-50 appearances. Picking a tile switches to the corresponding target, decade and all-POS view. Use `pairChart()` to change the six rows, `selectTarget()` to change the initial year or pinned words, `chart()` for the performance lines, `render()` for the cross-workset table and `heat()` for the word grid. Sections can be opened using `#view-democracy`, `#view-liberty`, `#view-freedom` or `#view-contexts`. The latter always shows democracy. Unavailable periods are skipped by navigation. The chart uses a shared vertical scale per metric.

From the repository root, after editing the site, run these with project libraries available. The argument `concepts` selects the expanded output directory. Omitting it rebuilds the original single-target edition.

```powershell
Rscript v4/view.R concepts
Rscript v5/check.R
node v4/check.js data/v5_20261221/index.html
```

To regenerate tables from private archived runs, run `Rscript v5/report.R`, `Rscript v5/audit.R final`, `Rscript v5/summary.R` and `Rscript v5/accounting.R` first. The reports require the original v4 CSVs and the v5 design and result directories. No manuscript rendering or targets store is involved.

| File in the v5 data directory | Unit |
|---|---|
| `coverage.csv` | New term and decade. Eligible volumes, keys before and after prior reservations, cap, union and selected holdouts |
| `samples.csv` | New term, decade and draw. Contributing volumes, pages and positives. The eligible and emitted counts refer to the entire selected union and repeat across draws |
| `scores.csv` and `performance.csv` | All targets. One row per reader and draw, or five-draw mean, respectively |
| `rankings.csv` and `support.csv` | All targets. Top 50 by spelling per draw and POS view, then recurrence and listed mass averaged over five draws |
| `common.csv` | Reader means on the intersection of decades with the 3,000-volume cap for all targets. Equal weight per decade |
| `crosswords.csv` | Each of the other two nouns as predictors, including zero listings, for fitted decades. `common_cap` marks the matched cap comparison |
| `overlap.csv` | Distinct HTIDs selected for both new worksets by decade, intersections of selected test volumes and shared bibliographic keys |
| `accounting.csv` | Elapsed CPU hours allocated and used per stage and state. Slurm job steps omitted from CPU totals to avoid double counting. The maximum sampled batch RSS in GiB can miss brief peaks |

## Private replication on Rāpoi

The checked-in resource table has no node exclusions. The December run reduced extraction concurrency to 44 paired tasks during group a and used `CONCEPT_EXCLUDE=amd07n01,amd03n04` for later groups after poor measured throughput. Recheck node performance for a fresh run.

The new private root is `/nfs/scratch/marquexa/concept-readers-20261221`. Never resubmit over a running group. Save drafts and retries in a separate directory if the data, split, preprocessing or model settings change. Run groups are ordered `a` through `f`. Within a target, `state/GROUP/requested` records the exact slices in each group. The last two transfers overlapped after all group e selections were frozen. The local archives are under `exports/v5-20261221`. Sparse page matrices remain on scratch. Keep book IDs and model checkpoints private.

1. Use a fresh root with directories `state logs raw lists results design checks`. Link `source` to the 13-term workset run, `cache` to the EF cache and `lib-candidate` to the pilot LiblineaR 2.50-2 library. Copy this folder as `v5`, the shared model files listed above, `pilot/{extract.py,matrix.py,read.R}`, `R/{pilot_validation.R,dfm_functions.R}` and `config/runs/democracy_v2.yml` preserving paths. Use LF shell scripts. Generate `resources.tsv` with `Rscript v5/schedule.R` from [cluster_resources.R](../cluster_resources.R). `CONCEPT_EXCLUDE` optionally omits nodes for a specific run.
2. For exact replication, restore the archived private `design/` and `state/GROUP/` files and verify selected EF coverage. To create a new design instead, stage validated `raw/TERM-YEAR.tsv.gz` tables, run `index()` from [collect_two.py](collect_two.py) on a compute node with the source worksets module path, and submit `bash v5/submit.sh GROUP design`. Use `bash v5/submit.sh GROUP design PREVIOUS_JOB_ID` for an explicit Slurm dependency if the previous group is still syncing and all its design directories are already complete. Never overlap the selection phase for the same target. It freezes all available unassigned slices and writes `state/GROUP/tasks.tsv` only after successful checks.
3. Once the design is verified, `bash v5/submit.sh GROUP extract` submits paired extraction, packing, preparation, linear and tree arrays with after-success dependencies. The launcher records IDs in `state/GROUP/jobs`. [job.sh](job.sh) restricts numerical libraries to one thread per worker. Keep the original image and saved pilot package.
4. Inspect the log and accounting of every stage. Submit `bash v5/submit.sh NAME archive GROUP` after both reader arrays succeed. [bundle.sh](bundle.sh) includes the frozen lists, design, tasks and per-draw RDS files for the requested group. Run `./v5/fetch.ps1 -Archive NAME` locally to verify SHA-256 and extract once. Save the corresponding `sacct -nP -j IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,Start,End,NodeList` output as `exports/v5-20261221/acct-GROUP.txt`. Keep separate exports free of duplicate job IDs.
