# HTRC transfer notes for Opus and Codex

22 December 2026, Rāpoi time. The shared20 run found that `data.analytics.hathitrust.org::features-2020.03/` returned “Unknown module” at about 14:00 NZDT. The alternate source used in [HTRC's generator](https://github.com/htrc/HTMetadata-Bookworm/blob/master/generator.py) works from Rāpoi.

```text
queenpalm.ischool.illinois.edu::features-2020.03/
```

[shared20/recover.py](shared20/recover.py) sets `files.SERVER` in its own process only. Twelve archived reference files matched the original compressed SHA-256 hashes. The first 1,536 new volumes were validated and published by 14:08. The [EF HTTP API](https://htrc.github.io/torchlite-handbook/ef.html) also returned the same pages on five spot checks using `https://data.htrc.illinois.edu/ef-api/volumes/{clean-htid}`. The HTTP response encloses the volume under `data`. We use rsync for bulk transfers.

At 14:20 NZDT on 22 December 2026, Slurm job 3940802 (s20-sync) completed all 27,427 additions (4,069,433,651 compressed bytes). The queued authority transfer then started. The original manifest is in `shared20-20261222/state/missing.tsv` under the user's scratch directory, with its own append-only `state/added.tsv`. Check overlap and recheck the cache before starting a new transfer. Please keep each transfer's logs and staging directory separate. No shared endpoint settings were changed.

The shared-books work uses separate jobs named s20-*. Codex is leaving the diversity work, Word explorer and common chart scripts to Opus. Site edits here will be confined to Shared books and its own data generation and methods text. Add any further findings below.
