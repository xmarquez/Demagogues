# English concept worksets and EF 2.0 synchronisation

The December 2026 Rāpoi run uses the 32 decade windows from `config/corpus.yml`, January 1700 through December 2019. Each of the following 13 search terms has its own workset in each decade. Keeping democracy and democratic separate allows the later comparisons to vary the word family without repeating ingestion.

| Term group | Search terms |
| --- | --- |
| Democracy | democracy, democratic |
| Freedom | liberty, freedom |
| Participation and institutions | equality, suffrage, representation |
| Republic | republic, republican |
| Other forms of government | aristocracy, monarchy, dictatorship, tyranny |

A term can match pages in a volume that also appears in another workset. Never add the per-term counts to estimate distinct storage. The catalogue filters reproduce all 1,560,224 eligible July democracy IDs with zero mismatches. A SOLR hit is a candidate for analysis. The page-level English, sentence and POS tests still apply later.

## Locations and progress

- Slurm job **3899497**, working directory `/nfs/scratch/marquexa/concept-worksets-20261220`.
- EF files go to `/nfs/scratch/marquexa/hathi-ef`, also reached through `/nfs/scratch/marquexa/corpora/hathi/hathi-ef`. Existing files are never replaced. The production targets store is independent of this run.
- `raw/TERM-YEAR.tsv.gz` contains every returned volume ID and matching page count, tab separated without a header. July supplied the 32 democracy tables. The two verified 1830s suffrage and equality responses are reused. New EF2 SOLR requests use English tokens and ten publication years, with one query at a time and a three-hour timeout. A complete terminal EOF, unique IDs and positive counts are required. A .part file cannot be used as a workset.
- `lists/TERM-YEAR.tsv.gz` has the same format after the project's catalogue filtering. The rights year falls in the requested decade and the first four-digit imprint year must be no later than that year. The catalogue language is eng. Each .unavailable file records eligible IDs outside the EF2 release. The presence of a list does not establish completion of transfers.
- `state/progress.tsv` records the completed slices. While running, in_cache includes the prior snapshot, subsequent verified additions and existing paths checked during staging. A final independent filesystem walk recomputes coverage for all 416 slices. `state/COMPLETE` is written only if no eligible ID is missing from that audit. It contains the distinct eligible count. `state/not_cached.ids` records gaps after an incomplete final audit.
- `state/bench.tsv` and `state/added.tsv` contain HTID, compressed bytes and SHA-256 for files added during the benchmark and main job respectively. A ledger entry can be absent following interruption between atomic publication and flushing. The final filesystem audit is authoritative. Existing cached files are checked for presence and nonzero size in that audit. Only new files get a full bzip2 integrity and embedded ID check.
- The 1830s, 1790s, 1860s, 1940s and 1990s have collection priority. Transfer order depends on which complete exports are already present. The SOLR and download queues proceed concurrently.

From the Windows project root, status alone or status plus a local checkpoint:

```powershell
.\slurm\worksets-status.ps1
.\slurm\worksets-status.ps1 -Fetch
```

The second command copies the completed tables and progress file into `exports/concept-worksets-20261220/`. It never downloads EF volumes or modifies the local targets store. A checkpoint reflects the files available at fetch time. Scratch is temporary and [not backed up](https://vuw-research-computing.github.io/raapoi-docs/storage/scratch/).

## Read tables offline

```r
source("R/workset_functions.R")
root <- "exports/concept-worksets-20261220"
all_hits <- read_ef_workset("democratic", 1830, root)
eligible <- read_ef_workset("democratic", 1830, root, eligible = TRUE)
Sys.setenv(HTRC_WORKSET_ROOT = normalizePath(root))
x <- workset_builder_resilient("democratic", 1830:1839, method = "snapshot")
```

The opt-in snapshot method supplies raw matches sorted by descending page count to preserve the pipeline's downstream catalogue joins. It accepts one English term and one complete decade. Missing files cause an error. The default pipeline still uses the existing source selection. The EF paths use the [official EF 2.0 rsync layout](https://htrc.atlassian.net/wiki/spaces/COM/pages/43288147/Downloading%2BExtracted%2BFeatures), including commas for dots in local IDs. The earlier pilot reader also checks legacy paths.

## First complete decade

The [1700–1709 check](coverage-1700.csv) found 1,099 distinct search hits and 807 catalogue-eligible volumes across the 13 terms. Of those, 81 were already cached. The one-off job 3899500 added the remaining 726, then checked the paths and sizes of all 807. Only 78 of the 807 belonged to the original democracy workset. The difference illustrates how selecting books by one word can affect a cross-term comparison. These are volume counts. Two terms can occur on different pages in the same volume.

`early.R` collected 12 complete 1700s responses locally, one at a time, while the cluster queried the 1830s. These small JSON files were copied to `seed/`. On a compute node `early_sync.py` used its own `first/` directory and a single short rsync batch. It published the tables after checking coverage. The additional ledger and summary are `state/early.tsv` and `state/early.csv`. The main job will include the same decade in its final audit. Neither one-off script is needed on restart.

## Resource controls and recovery

Two allocated CPUs, 8 GiB of memory and a nine-day walltime limit. One rsync request at a time with batches of at most 1,536 IDs. The next batch downloads while two threads check the current one. A 300 GiB free-space threshold pauses new batches. Staged files are checked through the end of the bzip2 stream and matched to their HTID. The cache entry is published with a no-clobber hard link. Avoid simultaneous jobs against this run folder. There is also an exclusive lock on `state/run.lock`.

Inspect `logs/worksets-JOBID.log`, `state/SYNC_PAUSED` and Slurm state before a restart. Four consecutive export errors abort the export queue. A failed transfer pauses file staging while the ID queue can continue. Address the failure first. Only after the previous job has ended, resubmit from the same run directory with `sbatch slurm/worksets.sh`. Completed raw exports and existing EF paths are reused. Use the new ID with the status script's `-Job` parameter. A prior pause file is historical after a restart, so check its timestamp. The scripts do not change the EF release, fall back to capped Bookworm results or request an unfiltered mirror.

## Reproduce from a fresh private directory

Copy this folder as `worksets/` plus `slurm/worksets.sh` into a new scratch directory. Create `logs`, `raw`, `lists`, `state`, `seed` and `slurm` there. Link `prior` to the December pilot directory with its snapshot, hashes and supplement, and `cache` to the intended EF cache. The initial inventory assumes that exact July cache. All matching and transfer work runs on compute nodes. The local-only tests run via `python3 -B worksets/test_worksets.py`.

On an allocated compute node, prepare the archive with the July image and check the independent catalogue filter before submitting the main job:

```bash
set -euo pipefail
umask 077
/usr/bin/apptainer exec --bind /nfs/scratch /nfs/scratch/$USER/containers/demagogues.sif Rscript --vanilla worksets/democracy.R
zcat prior/snapshot/archive/hathi_full_20230101.txt.gz | python3 -B worksets/catalog.py
python3 -B worksets/reconcile.py
```

The optional one-time benchmark requires the 1830s raw tables for democratic, equality and suffrage and the checked catalogue. It added 384 new files to the existing cache. It is unnecessary on resume. An incomplete all-years suffrage response from the earlier exploration is deliberately excluded.
