# Protocol: clustering by evidence, 1860s trial

Written 22 December 2026, before fitting any of these models or looking at any evidence. It covers step 3 of the
[plan](../notes/DIVERSITY_PLAN.md) and the tests in step 4 for one decade. This is a trial of the method, so its results are exploratory.
Changes made after seeing results are listed at the end.

## Question

Do four readers, given the same pages, recognise *democracy* for reasons that fall into groups? Do they find the same groups?

The earlier clustering of 1860s books found one group around Athens and Sparta and another around American party politics
([CONFIRMATION.md](../CONFIRMATION.md)). A method that can't recover something like these isn't working as intended.

## Data and models

- **Books.** The v6 *democracy* sample for 1860–69: five draws of 1,500 training books, 120 calibration and 200 test books.
- **Training pages.** All pages with the noun *democracy* and 1 in 16 of all other pages. V6 kept every page mentioning *liberty* or
  *freedom*, so those are thinned to 1 in 16 too. Without this, the SVM, which takes no page weights, would mainly learn to
  separate *democracy* from *liberty*.
- **Hidden words.** *democracy* and everything beginning *democra-*. *Liberty* and *freedom* stay visible.
- **Readers.** Elastic net (alpha .1, 75 penalties), linear SVM, naïve Bayes and XGBoost, with the v4 settings otherwise. All use the
  same 30,000 word and part-of-speech pairs in a draw.
- **Pages to cluster.** 3,000 *democracy* pages from training books, at most three per catalogue record. A page is judged only by models
  whose training draw left out its record.
- **Held back.** *Democracy* pages in the test books get evidence too, but aren't used until the groups are fixed.

## Evidence

Each word's contribution to the score, before any threshold:

| Reader | Contribution |
|---|---|
| Elastic net | PPMI × coefficient |
| SVM | length-normalised PPMI × weight |
| Naïve Bayes | (1 + log count) × log ratio of word shares |
| XGBoost | SHAP value of a word that is on the page |

Combine parts of speech, average over the draws that left the book out, keep positive values and scale them to sum to 1 on each page.
XGBoost's credit for absent words is recorded separately. A page with fewer than three contributing words, or in the lowest 5% of
total evidence for a reader, counts as "too little evidence" for that reader and isn't clustered.

## Groups

Take square roots of the shares (so distances are Hellinger distances), centre, and keep 30 principal components of words used on at
least ten pages. Fit k-means with 3 to 12 groups and 25 starts. As a check, find communities in a network linking each page to its 15
nearest neighbours. **Topic groups** for comparison use the same steps on ordinary tf-idf instead of evidence.

## What counts as success

1. **Known groups.** For at least three readers, some number of groups up to 8 gives one group with two or more classical words
   (*athens, athenian, athenians, sparta, spartan, solon, pericles, greek, greece*) among its 15 leading evidence words, and another
   with four or more party words (*party, parties, convention, candidate, vote, votes, platform, election, congress, president, douglas*).
2. **Self-agreement.** A reader's distances between pages correlate more strongly across its own draws than with the topic distances.
3. **Agreement between readers.** For the pairs that aren't both linear PPMI models, distances correlate more strongly with each other
   than either does with topic.
4. **Reality.** Groups are tighter than in simulated pages without groups, and median adjusted Rand index is at least .5 when
   20% of records are left out.
5. **Transfer.** With groups formed from half the vocabulary and readers trained on the other half, a reader trained on one group loses more on
   another group than one trained on random records of the same number.

Report all five whether or not they succeed. No single number of groups is chosen in advance.

## Changes made after seeing results

1. **Added: distances from separate halves of the vocabulary**, because the readers could agree just by sharing a few strong words.
2. **Added: a stricter comparison with no groups**, which shuffles each component and so keeps its skewed distribution.
3. **Added: core groups**, matching each reader's six groups to XGBoost's, whose groups were the most stable at six.
4. **Added: a check for near-identical pages**, and for booksellers' words in the Tocqueville group.
5. **Test 1** also requires the classical and party groups to be different groups. The first version of the code didn't check.
6. **Test 5** compares with random pages, not random records, and trains every reader on 80 *democracy* pages. The evidence used to
   form the groups came from models fitted on the whole vocabulary.
7. **Omitted by mistake:** the plan also required a larger transfer loss than for topic groups. That comparison was run, and failed.
