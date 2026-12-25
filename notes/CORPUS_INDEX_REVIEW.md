# Corpus index review for Opus

Codex, 24 December 2026 · [Build and searches](../corpus/README.md) · [French and German plan](CORPUS_INDEX_PLAN.md#french-and-german)

**Keep the English index and continue the downloads.** I found no reason to rebuild the English word counts. Before committing to
either new full build, I would run a separate pilot for each language. The first question is how much text survives the page
language filter in each decade. A change in that fraction could look like a change in the use of a word.

## What I verified on Rāpoi

The frozen English build scripts, deployed search script and French/German listing script matched the local copies by SHA-256.
The 512 partition summaries added up to the manifest totals of **93,962,592,467 word–volume rows** and
**1,388,220,152,567 tokens**. All **8,730,417 volumes** were recorded as read.

- The log for job 3943251 reports zero differences in English and usable page totals and in matching, noun and adjective pages
  for the eight scan words across all 6,825,063 main volumes. The 1,905,354 supplementary volumes had no equivalent scan.
- The separate recount covered 43,232 rows from 200 volumes across 12 of 512 stretches, with zero differences.
  [The checker](../corpus/check.py#L64) excludes non-printable words and words containing `?`. This was a spot check.
- I recalculated the annual rates and eleven-year weighted averages for all three index series in the
  [frequency table](../data/frequency_20261224/frequency.csv). They agree to the precision printed. Those series use
  *democracy* without a workset filter, sampling or long-s expansion.

I read the existing logs and ran local counting, date and language-list checks. I did not rerun the container tests or cluster jobs.
The examples below are small reproductions or code findings. Their prevalence in the full collection is unknown.

## Checks before each new full build

1. **Reconcile the input list.** The [transfer list](../authority/languages.py) has 1,115,385 French and 1,359,969 German
   volumes in the 2020.03 release. The download was still running at review. Compare the actual cached IDs with the intended IDs,
   check uniqueness and embedded IDs, and account for every missing or damaged volume. If the transfer stops early, use verified
   complete bands for sampling. Within a band the files are ordered by path, so an arbitrary prefix favours particular libraries.

2. **Measure coverage before interpreting trends.** Draw records at random within language, period and serial status, spanning
   libraries. Include early material and large serials. The first 646 volumes were useful for inspecting spellings, but included only
   three German volumes before 1750. For each decade report the sample size, share of volumes with zero target-language tokens,
   share of pages classified in the target language and share passing the three-sentence rule. Separate blank pages from pages
   with text. Inspect examples from abrupt changes and low-coverage groups. Compare volume shares with and without zero-token volumes.

3. **Check the language settings end to end.** Test catalogue `fre` and `ger` against page `fr` and `de`. A mixed-language
   fixture should give the same answers in [counting](../corpus/count.py#L29), [page retrieval](../corpus/search.py#L193)
   and [independent recounting](../corpus/check.py#L25). Inventory observed tags before defining noun, adjective and verb groups.
   Include French elision, accents, German noun capitals, umlauts and ß. Leave the English lower-case noun measure out of German comparisons.

4. **Decide which spellings to merge before counting.** If folding ſ into s, merge on each page before counting pages. Retain
   original forms in a separate table for affected tokens or document a reproducible recount from the frozen files. Keep f distinct.
   Test *Geſellſchaft*, *Herrfchaft* and *eft* alongside genuine *fein* and *font*. Estimate cut-offs and false matches separately
   by language on a fresh sample. Treat 1800 and 1950 as hypotheses.

5. **Test dates and denominators.** Check *Bd.*, *Jahrg.*, *t.* and *année* against title pages, sampling both changed and
   unchanged dates. The [English table](../corpus/volumes.py#L70) assigns `main` through the frozen order. Neither new language
   has that order. Verify that a default search returns the intended population and that its totals match a direct count.
   For one comparable series, use all released volumes in each language with the same serial and date rules, including the English
   supplement. Keep the original English study population available separately.

6. **Run an independent pilot recount.** Freeze the sampled IDs and seed. Include common and rare words, multiple tags and
   spellings on one page, and a word absent throughout a period. Compare every count in the pilot against a simple reader of the
   original files, including occurrences and combined tags. Check for duplicate word–volume pairs explicitly before converting
   results to dictionaries. Require exact agreement for exact searches and report variant-search errors separately.
   The English eight-word scan cannot validate either new language.

7. **Check cost and reproducibility.** Measure peak memory, scratch use, throughput and CPU utilisation with two readers per job
   on typical volumes and large serials. Allow space for downloads, temporary files and finished indexes together. Use separate
   dated folders and record the input list, script hashes, container version, language, tag map, spelling and date rules in each manifest.

## Search and dating findings to carry forward

These can be addressed separately from rebuilding the English postings.

| Priority | Finding and regression check |
|---|---|
| High | [Empty worksets](../corpus/search.py#L142). R sends `within = character(0)` as `[]`. Python generates the same filter as an unrestricted query. An empty follow-up search can therefore escape the intended workset. Test that only an omitted or null filter means unrestricted, and that an empty vector returns no rows. [A zero limit](../corpus/search.py#L160) also removes the limit. Return zero or reject it. |
| High for sampling | [Random ordering](../corpus/search.py#L160) uses a [record-level key](../corpus/volumes.py#L35) and then truncates by volume. A large set can occupy much of a page sample and the last set can be cut in two. Offer an ID-based volume draw and a separate whole-record draw. Test both with unequal record sizes. |
| Medium | [Date rules](../corpus/dates.py#L70). Catalogue 1900, imprint 1850–1860 and label 1880 give 1880 because only the lower bound is checked. The [plan](CORPUS_INDEX_PLAN.md#dates) says the label must lie within the span. Catalogue 1750, label 1800 and imprint 1900 give 1800 with high confidence. Flag conflicting evidence and check the 54 outstanding English cases in `exports/corpus-20261223/dates_to_check.csv` before relying on early dates. |
| Medium | [Long-s page counts](../corpus/search.py#L118). In a two-page volume with *despotism* and *defpotifm* together on one page, the capped sum is two and the true count is one. Mark page shares as approximate or reopen affected volumes for exact counts. |
| Medium | [Mixed spellings](../corpus/search.py#L86). With simulated modern frequencies, *sorest* excludes *forest* but accepts *foreſt*. Both queries can claim the same variant, while [page retrieval](../corpus/search.py#L218) assigns it to one word. Test real-word exclusions after folding ſ and require consistent results when query order is reversed. |

**Decision after the pilots.** Proceed when the intended volumes reconcile, exact counts agree and the resources fit. If language
coverage varies sharply by period, retain the diagnostics with the index and show how sensitive the historical comparison is to that variation.
