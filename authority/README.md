# Authority, authoritarian and authoritarianism

This folder builds worksets for three new target words, for the same readers as democracy, liberty and freedom
([v5](../v5/README.md)), and fits them. The results are in [AUTHORITY.md](../AUTHORITY.md).

HTRC is closing and its search is down, so the worksets are built from the volume files. Why this works, and which servers
still answer, is in [HTRC_TRANSFER.md](../HTRC_TRANSFER.md).

## How the worksets are built

1. **Order** ([order.py](order.py)). Take the frozen 2023 catalogue with the filters used for the other words, keep the
   volumes in the 2020.03 release, and put each decade's records in a random order. Words and the cache play no part. That
   gives 6,825,063 volumes in 4,263,690 records.
2. **Download** ([sync.py](sync.py)). The first tranche is one random volume from each of the first 20,000 records in a
   decade, or from every record where there are fewer: 443,090 volumes, of which 185,121 were not in the cache.
3. **Scan** ([scan.py](scan.py)). Count the pages of each volume that contain each word. Democracy, liberty and freedom are
   counted too, so all six can be compared in the same random books.

The volumes in a decade that contain a word are then a random sample of that word's workset. The same scan shows how common
the word is among all the books, which the search-based worksets could not.

**Differences from the first three words**

- The search missed about 5% of the volumes that contain a word. The scan includes them.
- The tranche takes one volume per record, chosen before looking for the word. In v5 the volume was chosen among those that
  matched. A record with many volumes is therefore a little less likely to be included here. If a decade needs more books,
  the order files list the other volumes, which would remove this difference.

The models were later fitted to books from both scans, so the first tranche is no longer the sample.

## Fitting the readers

The run folder is `/nfs/scratch/$USER/authority-readers-20261223`. It holds copies of the v5 inputs (`R`, `v2` to `v4`, `pilot`, `config`,
`penalty/common.R`) and links to `cache` and `lib-candidate`. The models and page reader are v5's, unchanged.

| Script | What it does |
|---|---|
| [choose.py](choose.py) | Lists every volume containing each word, then freezes the books for each decade. Same quotas as v5. Leaves out a decade with fewer than 100 training books per draw |
| [pages.py](pages.py) | Reads the chosen books and builds the page matrices. *Authoritarian* also counts as an adjective |
| [fit.R](fit.R) | Prepares the five draws and fits the four readers, with related words visible or hidden |
| [longer.R](longer.R) | Searches further for the elastic net's penalty in decades with fewer than 3,000 training books |
| [compare.py](compare.py) | Checks page counts against the scan |
| [control.R](control.R) | Checks a rerun of *liberty* in the 1780s against the published results |
| [fetch.sh](fetch.sh), [tables.R](tables.R) | Copy the fits to `exports/authority-20261223`, then make `data/authority_20261223` |

`fit_submit.sh BATCH` queues every stage for the decades in `state/BATCH/items`. Limits are in `fit_resources.tsv`, copied from
`authority_reader_resources()` in [cluster_resources.R](../cluster_resources.R). Finished pieces are skipped. The run took about 80 minutes. One reading
task ran out of memory at 2 GB and was rerun. The whole run used about 120 CPU-hours. Memory limits have since been lowered to fit what each stage used.

The tables have the columns of `data/corrected_20261222`. Files that start `family_` have every *authorit-* word hidden, `penalty.csv` records
the elastic net's search, and `coverage.csv` gives the number of books in every decade, including those left out.

## What changed in the download

| | December | Now |
|---|---|---|
| Server fault | Stops after three or four quick failures | Waits and retries for about 48 minutes, then can be resubmitted |
| A refused file | The whole batch fails | Logged in `state/failed.tsv`; the rest continues |
| Streams and CPUs | 1 stream, 2 CPUs | 3 streams, 8 CPUs (4 for the first tranche), with checks in separate processes |

Checking files was the bottleneck: the larger December downloads kept both CPUs about 92% busy.

## Downloading the rest

Because HTRC is closing, the remaining eligible volumes are being downloaded too, so that a workset for any word can be
built later. [rest.py](rest.py) lists what is not cached, in bands of 20,000 records per decade that follow the frozen
random order. If the mirror disappears partway, every finished band is still complete records for a random sample of books.
This runs in its own folder, `/nfs/scratch/$USER/english-2020-20261222`, with the same scripts and a link to `order`.

Scratch is temporary and not backed up. The files need a permanent home.

### Books and serials the date filter left out

The filter used for every study needs an imprint year no later than the catalogue year. It leaves out 127,843 English books and other
non-serials that do have a catalogue year from 1700 to 2019; about half have no year in the imprint. [extra.py](extra.py) lists
them, and 119,888 are in the 2020.03 release. They were downloaded on 23 December 2026 (18 GB, none failed) from
`/nfs/scratch/$USER/english-extra-20261223`. `state/supplement.tsv` there gives each one's catalogue and imprint years.

About 1.9 million serial volumes were left out the same way. They follow the books, from
`/nfs/scratch/$USER/english-serials-20261223`, in bands of about 200,000 volumes made of whole records in random order. If the mirror
disappears partway, the finished bands are complete runs of a random sample of serials.

**Both are a supplement.** They are not in the frozen order or in either scan, and their dates are less reliable. Don't add them to a random
sample drawn from that order.

```bash
bash authority/submit.sh extra [serials]                     # list them; links to catalogue.txt.gz and release.txt
AFTER=JOBID HOW=afterok bash authority/submit.sh sync 3
```

### French and German

Queued on 24 December 2026, from `/nfs/scratch/$USER/languages-20261224`, into the same cache. [languages.py](languages.py) lists every volume with either
catalogue language and a catalogue year from 1700 to 2019: 2,475,354 in the release (1,115,385 French, 1,359,969 German), about 720 GB. Unlike the English list, it
doesn't filter on the imprint. Books come first (bands 0 to 8), then serials (bands 9 to 12). Each band holds complete records in random order.

```bash
bash authority/submit.sh languages fre ger                   # eleven minutes
AFTER=JOBID HOW=afterok bash authority/submit.sh sync 3
```

The English serials download used 77% of its 8 CPUs and 1.6 of its 6 GB, so `sync` now asks for 3 GB. It keeps 8 CPUs: with 6 on a busy machine it ran at 27 files a second, so it was moved to an idle one (`-w`).

## Scanning the rest

The first scan reads one volume per record, so it can miss a word that occurs in only one volume of a set. Its 1860s sample
has no *authoritarianism*, although A. J. Davis's *The Great Harmonia* (1860) is one of the sampled records: the word is in
volume 5, and another volume was drawn. The first scan therefore can't date a word.

The second scan covers the 6,381,973 volumes the first left out. It runs in `/nfs/scratch/$USER/english-scan-20261222`,
which has no `tranche.tsv` and links to `cache`, `order` and the download's `failed.tsv`. Volumes it cannot read are listed
in `.damaged` files beside the results; a shard with more than about one in a thousand saves nothing. A trial of 1,680
volumes took 0.23 seconds each and 0.4 GB for a two-shard task.

```bash
TASKS=0-1 bash authority/submit.sh scan 9600 200000     # trial on finished bands, saved in trial/
AFTER='SYNC?afterok:RETRY' HOW=afterok bash authority/submit.sh scan 480     # after either download job succeeds
```

## Results of the two scans

Finished on 23 December 2026. Together they cover all 6,825,063 volumes in the frozen order, once each. None was absent or damaged. One
task ran out of memory on a very large volume and was rerun with 8 GB.

Volumes containing each word, by corrected year (`best_year` in [the table of volumes](../corpus/README.md)):

| Decade | Volumes | *authority, authorities* | *authoritarian(s)* | *authoritarianism* |
|---|---:|---:|---:|---:|
| 1850s | 106,321 | 85,979 | 11 | 3 |
| 1860s | 111,270 | 85,146 | 17 | 3 |
| 1870s | 132,714 | 106,934 | 30 | 1 |
| 1880s | 186,912 | 150,784 | 103 | 4 |
| 1890s | 280,951 | 221,354 | 241 | 27 |
| 1900s | 394,219 | 308,458 | 486 | 63 |
| 1910s | 448,594 | 335,193 | 988 | 301 |
| 1920s | 295,211 | 219,089 | 2,027 | 608 |
| 1930s | 241,394 | 173,483 | 6,494 | 2,075 |
| 1940s | 251,481 | 176,510 | 14,851 | 5,011 |
| 1950s | 353,213 | 233,008 | 26,375 | 10,225 |
| 1960s | 600,955 | 390,117 | 54,252 | 21,800 |
| 1970s | 794,432 | 514,211 | 75,799 | 30,336 |
| 1980s | 883,946 | 572,200 | 85,060 | 32,179 |
| 1990s | 884,127 | 584,148 | 97,811 | 38,298 |
| 2000s | 565,926 | 393,979 | 73,522 | 28,756 |
| 2010s | 37,058 | 27,035 | 3,841 | 1,508 |

These are volumes, not works: they include duplicate copies and every volume of a serial. A volume counts if the word is on any English page,
as any part of speech. The usable number for fitting will be smaller. Some early volumes are still misdated, because the file holds a
different or later book. `exports/corpus-20261223/early_authoritarian.csv` lists every hit before 1900 and marks those whose text mentions much later years.

## Running it

The run folder is `/nfs/scratch/$USER/authority-20261222`. It links to `cache` (the shared `hathi-ef`), `catalogue` (the
`state` folder of `concept-readers-20261221`) and `release.txt` (the 2020.03 file listing). Job numbers are in `state/jobs`.

```bash
bash authority/submit.sh order 20000             # once; refuses to replace a frozen order
AFTER=JOBID bash authority/submit.sh sync 3      # three streams; resubmit to continue after a stop
AFTER=JOBID bash authority/submit.sh scan 96     # refuses to save a shard with undownloaded volumes
```

In the second folder:

```bash
AFTER=JOBID bash authority/submit.sh rest               # list what is missing once the first download ends
AFTER=JOBID HOW=afterok bash authority/submit.sh sync 3
AFTER=JOBID HOW=afternotok bash authority/submit.sh sync 3   # one automatic second attempt
```

To stop a download cleanly, create `state/STOP` in its folder. Delete that file before resubmitting.

Test locally with `py -B authority/test.py`. Volume lists stay on scratch and in `exports/`.
