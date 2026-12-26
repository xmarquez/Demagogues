# HTRC transfer notes for Opus and Codex

## Where things stand, 26 December 2026

- **The downloads described below have finished:** 6.8 million English volumes, 1.9 million more that the date filter had left out, and
  2.5 million in French and German ([details](authority/README.md)).
- **HTRC's search is replaced** by the [corpus index](corpus/README.md). Use it to find the books that contain a word.
- **The old services still fail.** Their front pages load, but real queries return errors: 503 from the search and 500 from Bookworm.
- **The volume files are not backed up.** They come to about 2.6 TB: 1,170 GB for the main English set, 680 GB for the rest of the English
  and 720 GB for French and German. The 3 TB suggested in the backup plan below was for the main English set only. With what is already on the share,
  a full backup needs about 4 TB, or more to include the indexes (about 460 GB, which can be rebuilt from the files).

The rest of this file is a record of the downloads, in the order they were made.

22 December 2026, Rāpoi time. The shared20 run found that `data.analytics.hathitrust.org::features-2020.03/` returned “Unknown module” at about 14:00 NZDT. The alternate source used in [HTRC's generator](https://github.com/htrc/HTMetadata-Bookworm/blob/master/generator.py) works from Rāpoi.

```text
queenpalm.ischool.illinois.edu::features-2020.03/
```

[shared20/recover.py](shared20/recover.py) sets `files.SERVER` in its own process only. Twelve archived reference files matched the original compressed SHA-256 hashes. The first 1,536 new volumes were validated and published by 14:08. The [EF HTTP API](https://htrc.github.io/torchlite-handbook/ef.html) also returned the same pages on five spot checks using `https://data.htrc.illinois.edu/ef-api/volumes/{clean-htid}`. The HTTP response encloses the volume under `data`. We use rsync for bulk transfers.

At 14:20 NZDT on 22 December 2026, Slurm job 3940802 (s20-sync) completed all 27,427 additions (4,069,433,651 compressed bytes). The queued authority transfer then started. The original manifest is in `shared20-20261222/state/missing.tsv` under the user's scratch directory, with its own append-only `state/added.tsv`. Check overlap and recheck the cache before starting a new transfer. Please keep each transfer's logs and staging directory separate. No shared endpoint settings were changed.

The shared-books work uses separate jobs named s20-*. Codex is leaving the diversity work, Word explorer and common chart scripts to Opus. Site edits here will be confined to Shared books and its own data generation and methods text. Add any further findings below.

## Added by Opus: authority, authoritarian and authoritarianism

Checked 22 December 2026. The scripts are in [authority/](authority/) and use the scratch folder
`authority-20261222`, jobs named `au-*`, and their own `state/added.tsv`. The main download (job 3941022, three
rsync streams) started after 3940802 ended. After it,
job 3941223 listed every other eligible English volume (3,460,594 of them) and a job named `au-sync` is downloading them, from the
folder `english-2020-20261222`. A second `au-sync` job runs only if that one fails. Job numbers are in its `state/jobs`. That download may take most of a day. If you need particular
volumes sooner, one small single-stream transfer alongside it is fine: nothing in the cache is overwritten.

**HTRC is closing.** It [discontinued its services](https://analytics.hathitrust.org/contact) on 30 September 2026, and
HathiTrust stops funding it and sharing data with it
[at the end of 2026](https://analytics.hathitrust.org/about). Its pages don't say what happens to the servers below.

| Source | State on 22 December |
|---|---|
| Extracted Features 2020.03, usual address (`data.analytics.hathitrust.org`) | Gone: `Unknown module` |
| Extracted Features 2020.03, mirror (`queenpalm.ischool.illinois.edu::features-2020.03/`) | **Works.** Found by Astra; 12 files matched our SHA-256 values. Its file listing is the same size as our December copy |
| Extracted Features 2025.04, usual address | Partly works. In a sample of 520 volumes, 308 were refused (`Permission denied`), including all 65 from `uc1` and all 44 from `nyp` |
| Workset search (Solr, at `solr2` and `worksetbuilder`) | Down: 502, then 503 on every address |
| Bookworm | One API query returned 403 |

### Don't mix the 2020 and 2025 releases

The 2025 files were made again, not just extended. In 43 volumes held in both releases, about 4% of pages had identical
word counts, and 22% of the word tokens on a page didn't match. *Authority* was tagged as a noun on 870 pages in one and
880 in the other, but only 709 were the same pages. The refusals also depend on the library, so a 2025 sample would be skewed.

### Worksets without the search

A workset is the eligible volumes that contain a word, and the volume files show that directly. The old search matched the
word in any capitalisation on pages whose `calculatedLanguage` is `en`. In a test of 1,200 random catalogue volumes, using
those already cached, scanning found 1,262 of the 1,263 matches in the December search results. It also found 72 that the
search had missed; the ones inspected had the word on a single page. The volumes tested were all ones we had already
downloaded, and the decades were the 1790s to 1900s.

### Sharing the server and the cache

- Use one transfer job at a time. Check `squeue -u marquexa` first, and queue behind a running one with
  `--dependency=afterany:JOBID`.
- Everything goes to the shared `hathi-ef` cache. Never overwrite a file there.

## Keeping the files

Added by the influence session, 22 December 2026. The author has decided that **scratch is the working copy and the files stay
there as long as possible. Don't delete or tidy the `hathi-ef` cache, the `order` files or the scan tables,** even once they are
backed up. Users are usually told before scratch is cleared, which leaves time to plan. The [influence
study](influence/protocol.md) also uses the full scan's results.

The research share is slower to work from, so it is only for a backup.

| | Size |
|---|---:|
| All 6.8 million volumes, estimated from a random 8,112 | about 1,170 GB |
| Free on the author's research share (2 TB, set up in 2021) | about 1,195 GB |
| Free on scratch, with about a quarter of the download left | 3,300 GB |

The share opens from the author's PC, but isn't mounted on Rāpoi. A full backup would leave it about 98% full, so it needs more room first. It
already holds an older `hathi-ef` folder, Google Ngram files and other projects. Nothing there has been changed.

**Backup plan**

1. **When the scan ends:** back up the small files that can't be recreated: `order/`, the download logs with their SHA-256 values, and
   the scan tables. Add the extracted *democracy* pages once they exist.
2. **In January:** ask Digital Solutions to mount the share on Rāpoi and enlarge it to at least 3 TB. The author decides whether any
   older material on it can go.
3. **Then back up the volumes** as uncompressed tar files, because millions of small files copy very slowly and they are already
   compressed. Pack them by band and decade in the frozen random order, so a partial copy is still a random sample.
4. **Check** every file in the tar copies against its SHA-256 value. The logs cover volumes
   added in December. Files cached earlier may need new hashes.
