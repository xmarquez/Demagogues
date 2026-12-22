# Hiding the related words of democracy, liberty and freedom

The published readers hide only the exact word, so *democratic* can help to recognise *democracy*. This refits all four readers for the three
words in all 32 decades with the relatives hidden too. It is what the "Related words" control in the [word explorer](../docs/index.html) shows.
*Authority*, *authoritarian* and *authoritarianism* had this from the start ([AUTHORITY.md](../AUTHORITY.md)).

| Word | Also hidden |
|---|---|
| *democracy* | words starting with *democra-* |
| *liberty* | *liberties*, and words starting with *libertarian-* |
| *freedom* | *free*, *frees*, *freed*, *freer*, *freest*, *freeing*, and words starting with *freedom-* |

These are the families of the [Shared books study](../v6/refit.R). *Liberal* and *liberalism* stay visible.

**What stays the same.** The saved training draws, calibration and test books of v4 (*democracy*) and v5 (*liberty*, *freedom*), the model settings,
the seeds and the longer penalty search. A hidden word is dropped from the 30,000-word vocabulary and not replaced. Each fit chooses its own
penalty and number of trees again. The test books are the published ones, so this is a second look at the same books.

## Results

Run on 23 December 2026. [Tables](../data/families_20261223/). Mean average precision, 1830s to 2010s (19 decades), related words visible and hidden:

| Word | Elastic net | Linear SVM | Naïve Bayes | XGBoost |
|---|---:|---:|---:|---:|
| *democracy* | .264 → .238 | .258 → .236 | .160 → .151 | .270 → .242 |
| *liberty* | .204 → .203 | .191 → .189 | .162 → .161 | .202 → .198 |
| *freedom* | .200 → .193 | .192 → .186 | .162 → .157 | .198 → .193 |

*Democracy* leans on its relatives most and *liberty* hardly at all.

**The main historical finding holds.** Of the 140 top-50 lists for *democracy* from the 1830s to the 1890s, *liberty* was on 121 with *democratic* and its
relatives visible and is on 118 with them hidden. In the 1990s to 2010s it was on 8 of 60 and is on 9. *Freedom* is on all 60 late lists either way. These
lists share books, so they are not independent trials.

**Limits.** In 20 of 480 fits the elastic net chose the last of its 65 penalties, all before the 1830s and all but one for *democracy*. The published fits
do the same in 16 of 480, all for *democracy* from the 1720s to the 1810s. The website keeps 65 values on both sides, so that a difference comes from
hiding the words. A longer search in the ten decades concerned moved their mean test score by -.009 to +.026 (`longest_ap` in `family_penalty.csv`).
XGBoost used all 600 trees in 90 of 480 fits, against 65 in the published ones.

**Checks.** With nothing extra hidden, the code gave back the published scores and word weights in all 15 draws of three test decades. Every decade's test pages
and positive pages equal the published ones.

## Running it

The run folder is `/nfs/scratch/$USER/family-readers-20261223`, with copies of the v4 code and links to the v4 and v5 folders, which are only read.

```bash
bash families/submit.sh test linear tree linear-control tree-control   # three decades, also with nothing extra hidden
Rscript --vanilla families/control.R test                              # in the container: must equal the published results
bash families/submit.sh all linear tree
```

Then, on this computer, `bash families/fetch.sh USER@raapoi.vuw.ac.nz` and `Rscript families/tables.R`, which writes `data/families_20261223`.
The run used 60 CPU-hours at 87% CPU. Limits in `resources.tsv` are copied from `family_reader_resources()` in [cluster_resources.R](../cluster_resources.R).
