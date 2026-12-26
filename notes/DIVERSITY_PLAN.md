# Plan: diversity, novelty and clusters of usage

Drafted 22 December 2026. Step 1 is done, and steps 3 and 4 have had a trial on the 1860s
([results](../diversity/README.md)). The other steps haven't been run.

## What we want to know

1. **Breadth.** Are the pages that mention *democracy* more or less alike in some decades than in others?
2. **Clusters.** Do they fall into groups with similar usage, and do different readers find the same groups?
3. **Novelty.** Which books, and which associations, were new when they appeared, and which of them lasted?

"Usage" here means the other words on the page. It can't show the sense an author intended.

## Order of work

| Step | What | Needs |
|---|---|---|
| 1 | Finish v6 by refitting its models | Done |
| 2 | Breadth: dissimilarity between pages | v6 page data |
| 3 | Clusters of evidence, compared across four readers | 1860s trial done |
| 4 | Test the clusters | 1860s trial done, except reading the pages |
| 5 | Novelty of associations | Saved v4 weights and corrected elastic net |
| 6 | Novelty of books | Steps 2 and 3, on the v4 books |

Step 5 can start at any time.

## Step 1. Finish v6 (done, 22 December 2026)

All of the v6 elastic nets were refitted with 75 penalties instead of 35. The main findings hold, and
[DEMOCRACY_V6.md](../DEMOCRACY_V6.md) reports them. For the steps below, the refit also saved:

- the full weights for every fit, with the training counts needed to work out each word's PPMI on a page;
- a score for every test page;
- fits that hide each word's whole family: *democra-*; *liberty*, *liberties* and *libertarian-*; and *free*, its verb and
  adjective forms, and *freedom-*. The other two nouns stay visible in these fits.

These are in `exports/v6-refit-20261222/`, which is private. The older v6 page groups don't use the penalty and weren't
refitted. They mostly describe topic and genre, so don't build on them.

**A limit for the later steps.** In the sample matching any of the three searches, the *democracy* fits for the 1830s and 1860s are
unreliable because there are so few *democracy* pages. Use the other two samples there.

## Step 2. Breadth: how alike are two pages?

**Measure.** Take two *democracy* pages from different books and measure how different their words are. Average over many
pairs. Do the same for pages without the word from the same books. The result to report is the gap:

> concentration = 1 − (average distance between *democracy* pages ÷ average distance between other pages)

Zero means *democracy* pages are as varied as the rest of their books. Higher means they are more alike. Using the ratio
removes some of the change caused by the books themselves.

**Procedure**

1. Hide *democracy*, *liberty*, *freedom* and their families on every page.
2. Draw the same number of words from each page (100 to start), because short pages look more different from each other.
   Report how many pages are too short to use.
3. Use one vocabulary and one set of word weights for all decades. Require each word to occur in a minimum number of books,
   so that scanning errors don't pass for variety.
4. Draw one page per book, the same number of books in every decade, and repeat 200 times.
5. Main distance: cosine distance on tf-idf. Check: Jensen–Shannon divergence between equal-sized bundles of pages. Single
   pages have too few words for it.

**Between or within books.** Also compare two *democracy* pages from the same book, at least ten pages apart. If these are
much more alike than pages from different books, usage is mostly specific to books. If not, individual books range widely.

**Comparisons.** Do the same for *liberty* and *freedom*. Use the sample of books that match all three searches as the main
comparison between words, and the *democracy* sample for *democracy* alone. The combined sample has too few *democracy*
pages in the early decades (91 test pages in the 1830s).

**The claim to test.** The v6 groups hint that *democracy* broadened until about 1900 and then narrowed. That came from
looking at the v6 test books, so those books can't confirm it. Test it on the v6 training books, then on v4 books that
v6 never used. The two studies overlap, so match on the catalogue record and drop the shared ones. That leaves at least
8,700 v4 training records in each v6 decade from the 1900s on, but only about 530 in the 1830s. Count the claim as supported only if concentration rises from the 1900s to the 2000s in both, by more than it does for
*liberty* in the v6 books, with a book-resampling interval that excludes zero.

## Step 3. Clusters of evidence

**Trial result, 22 December 2026.** On 1860s books the four readers found similar groups, including the expected classical and
party-politics ones. But the groups rest on a few strong clue words, and they lost less in the transfer test than plain topic
groups did. Read sample pages before extending this to other decades. Details are in
[diversity/README.md](../diversity/README.md).

**Idea.** For each *democracy* page, ask which words made the model think *democracy* was there, and how much each
contributed. Group pages by those reasons and not by their overall topic. Two pages about constitutions, one
recognised by *party* and *vote* and the other by *Athens* and *oligarchy*, would then be separated.

**Contribution of each word on the page**

| Reader | Contribution | Saved already? |
|---|---|---|
| Elastic net | Word's PPMI on the page × its weight | Yes, v4 (corrected) and v6 |
| Linear SVM | Word's length-normalised PPMI × its weight | v4 yes |
| Naïve Bayes | 1 + log count × log ratio of word shares | v4 yes |
| XGBoost | SHAP values, which are signed, unlike its usual importance | No. Only importance was saved, so it must be refitted |

Every reader also needs the page data on Rāpoi, because contributions are worked out page by page.

**From contributions to groups**

1. Fit all four readers on the same v6 books, with the word family hidden. V6 kept every *liberty* and *freedom* page but only 1 in
   16 of the pages with none of the three words. The SVM can't take page weights to correct this, so keep 1 in 16 of **all**
   pages without *democracy* and train every reader on that set.
2. Use only pages from books the model wasn't trained on. Each v6 draw leaves out most of the training pool, so there are
   enough pages without touching the test books.
3. Combine parts of speech. Keep positive contributions from words on the page and scale them to sum to 1. This puts the
   four readers on one scale. Record negative contributions, and XGBoost's credit for *absent* words, separately.
4. Set aside pages with too little evidence to classify, and report them as their own group. **Pages that no reader
   recognises may be the unusual usages**, so read some of them.
5. Measure distance between pages (Hellinger, which suits shares), reduce the dimensions and cluster. Use k-means with 3–12
   groups, and check it with a network method that doesn't require choosing the number.
6. Cluster each decade separately, then link groups across decades by their words. Also fit all decades together, with
   equal pages per decade, as a check.

**Books.** Describe each book by the share of its *democracy* pages in each group. That shows whether it has one usage or
several, and avoids forcing it into one group.

**Diversity from the same data.** The average distance between two pages' evidence is a second measure of breadth: how many
different *reasons* there are for recognising *democracy*. Compare trends within a reader. Levels differ between readers,
because naïve Bayes spreads evidence over many more words than the elastic net.

## Do the readers agree?

All four readers judge the same pages, so their results can be compared directly:

1. **Without clusters.** For each pair of readers, correlate their distances between the same pairs of pages. This doesn't
   depend on the number of groups and is the main result.
2. **With clusters.** Compare groupings with the adjusted Rand index, then match groups by the pages they share.
3. **Core groups.** Find pages that at least three of the four readers put together. These are the safest usages to name.
4. **Disagreements.** List the books the readers divide differently. Those are where the "models as readers" argument has
   most to say.

Two yardsticks are needed to interpret agreement:

- **Upper:** the same reader trained on different draws. Readers can't be expected to agree with each other more than with
  themselves.
- **Lower:** groups made from the plain page text. If the readers agree no better than each does with plain topic groups,
  they are only agreeing about topic.

The elastic net and SVM are similar models using the same word weighting, so their agreement says little. Agreement between
XGBoost or naïve Bayes and either of them is stronger evidence.

## Step 4. Are the groups real?

K-means always returns the number of groups requested. Before naming any group, check that it passes these tests:

1. **Better than no groups.** Clusters are tighter than in simulated pages that have the same overall spread but no groups.
2. **Stable.** The group comes back when 20% of books are left out and when the model is trained on another draw.
3. **Transfer.** A reader trained on one group does worse on another than a reader trained on an equal-sized random set of
   books. Groups defined by their words would pass this almost automatically, so form them with a random half of the
   vocabulary and test them with the other half. They should also lose more in transfer than plain topic groups do.
4. **Readable.** Someone reads about ten central and ten random pages per group, without seeing its top words, and says what
   they have in common. HathiTrust page images allow this for out-of-copyright books. Keep volume IDs in `exports/`.

If no grouping passes, report that usage is a continuum. That would be a finding too.

## Step 5. Novelty of associations

**When did a word first become a clue to *democracy*, and was it the word or the association that was new?**

- **Arrival:** the first decade in which a word has positive weight in at least four of five draws, and also in the next
  decade.
- **New word or new link:** compare arrival with how often the word occurs on the training pages. Counts were saved for the
  30,000 commonest words in each sample. *Freedom* was a common word long before some models used it as a clue, so that would be a new link. A newly coined word would be a new word.
- **Lasting or passing:** whether it is still a clue 30 years later.

Do this for each reader separately and report where they disagree, as they do about *freedom*. Start with the 1830s, when
samples reach 3,000 books. Test several cut-offs, because the elastic net's arrivals depend on its penalty.

## Step 6. Novelty of books

This is where the Kullback–Leibler idea fits best. For each book, compare its *democracy* pages with those of earlier and later
decades:

- **Novelty:** how surprising the book is given the previous decade.
- **Transience:** how surprising it is given the next decade.
- **Resonance:** novelty minus transience. High values mean the book was new and later books resembled it.

The pipeline already does this for whole decades (`kl_matrix_to_df()`), but using model weights, which is subject to the
problem described under "What not to use". Here it should use the shares of evidence groups, fitted on all decades
together. Shares over a few groups avoid the many zeros that make Kullback–Leibler unstable on single words.

- Use the v4 books: 19 consecutive decades from the 1830s with full samples. V6's six decades are too far apart.
- Subtract the novelty of other pages in the same book. Otherwise a new genre looks like a new idea about democracy.
- **Reprints are a serious problem.** HathiTrust gives the date of the edition, so an 1890 printing of Tocqueville counts as
  1890. Find repeated titles and authors, keep the earliest, and report results both ways.
- The first and last decades have no past or future to compare with.

## Controls for every step

- Equal numbers of books and pages, and equal words per page, in every decade.
- Resample books, not pages, for intervals.
- Repeat with books only (no serials), with UK and US books separately, and without bibliographies and front matter.
- Choose settings on the calibration books. Fix them in a protocol file before looking at the other results.
- Say which books each result used and whether they had been examined before.

## What not to use

- **Entropy of model weights.** In the v2 elastic nets (3,000 books, original search), mean entropy per decade correlates .997
  with the log of the number of positively weighted words. It measures the size of the model.
- **Average precision over time.** It follows how common the word is.
- **The confirmation study's "effective number of groups".** With five groups it is always between 4.1 and 5.0, close to the
  maximum, so it can't show change.

## Cost and files

Estimates, based on the measured cost of v4, v6 and the penalty check:

| Work | CPU-hours reserved |
|---|---:|
| V6 refit, with the longer search and family-hidden version (done) | 25 |
| All four readers on v6 books (the 1860s took 1.0) | about 6–10 for six decades |
| Breadth, contributions and clustering | under 5 |
| Transfer tests | 5–10 |
| Novelty of associations | none (runs locally) |
| Novelty of books, including refitting XGBoost on v4 books | 10–20 |

Test one task from the largest decade first and adjust.

**The v6 page data were still on Rāpoi scratch on 22 December. Check the v4 data before step 6.** Scratch is temporary. V6's page extraction took
6.6 CPU-hours, so it can be repeated if necessary.

Code goes in a new `diversity/` folder with its own README, protocol and tests. Private results go in
`exports/diversity-<date>/` and aggregate tables in `data/diversity_<date>/`. Reuse `coefficient_mass()` and
`coefficient_agreement()` from `R/coefficient_stability.R`, and the scoring functions in `v2/model.R`.

## Decisions for the author

1. **Which readers count as agreement?** Suggested: three of four, including XGBoost or naïve Bayes.
2. **Should *liberty* and *freedom* be visible as evidence for *democracy*?** Suggested: visible when clustering evidence, since
   they are part of the story, and hidden when comparing the breadth of the three words.
3. **Who reads the sample pages?** Reading 20 pages for each group is the slowest part of the work, and the part that turns
   groups into interpretations.
