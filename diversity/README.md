# Clustering pages by evidence: 1860s trial

Run on 22 December 2026. This was a trial of the method on one decade, so everything here is exploratory. The
[protocol](protocol.md) was written before the models were fitted. The wider plan is in
[notes/DIVERSITY_PLAN.md](../notes/DIVERSITY_PLAN.md).

## The question

For each page mentioning *democracy*, which words made a model think so? If pages are grouped by those words, do four
different models find the same groups?

## The answer so far

**The four models find similar groups, but the groups rest on a few strong clue words.** They are better described as kinds
of clue than as kinds of usage, until someone has read the pages.

2,717 pages from 1,772 catalogue records had enough evidence for all four models. At least three models agreed on the group
for 88% of them (15% if the models' groups were unrelated). All four agreed on 48%.

| Group | Pages | Leading evidence |
|---|---:|---|
| American party politics | 703 | *party, republican, candidate, union, convention, slavery, Douglas* |
| Mixed: Athens, equality, America | 681 | *athens, people, equality, america, social, liberty* |
| Forms of government | 556 | *government, people, despotism, monarchy, republic, constitution* |
| Aristocracy and class | 366 | *aristocracy, monarchy, oligarchy, conservatism, class* |
| Tocqueville's title | 95 | *tocqueville, america, alexis, de, reeve* |

The names are mine, from the words alone. Models were given six groups each. XGBoost's sixth had no counterpart in the others.

- **The mixed group is not one usage.** With eight groups, every model separates about 130 pages on Athens.
- **The Tocqueville group is mostly about a book, not a concept.** Every page names him, and 27% have at least two
  bookseller's words such as *vols* or *edition*, against 0–4% in the other large groups.

## The tests

| Test set in advance | Result |
|---|---|
| 1. Finds the classical and party groups | **Passed** by all four models, at every number of groups from 3 to 12 |
| 2. A model agrees with itself more than with topic | **Passed**: .85–.97 across training draws, against .10–.49 with topic |
| 3. Unlike models agree with each other more than with topic | **Passed as written**: .59–.80, against .11–.49. See the first caution below |
| 4. Tighter than data with no groups, and stable | **Passed**: always tighter; median agreement .54–.99 when 20% of records are left out |
| 5. Transfer to another group is worse than from random pages | **Passed**: ROC AUC falls by .11–.14 from another group, .06–.07 from random pages |
| From the plan: transfer loss is larger than for topic groups | **Failed**: topic groups lose .22 |

The last test was in the plan, but was left out of the protocol by mistake.

## Cautions

1. **Agreement depends on shared words.** With distances computed from two separate halves of the vocabulary, a model barely
   agrees with itself (.11–.24; topic .64), and different models agree at .10–.22. On this stricter version, naïve Bayes is
   closer to topic (.24–.26) than to any other model, so test 3 would fail for its pairs. Typical pages get
   most of their evidence from few words: an effective 10 for XGBoost and 26–47 for the others.
2. **There is no natural number of groups.** The network method found 14–19, which match the six only partly (.27–.51).
3. **Reprints.** 305 pages closely match a page in another catalogue record. Keeping one of each hardly changed the models'
   groups (.84–.99 agreement with the originals).
4. **The transfer test is not fully independent.** Groups were formed with half the words, but the evidence came from models
   fitted on all of them. The random comparison drew pages, not records.
5. **Nobody has read the pages yet.**

Two further results: on 667 held-back pages from the test books, the models agreed about as well as on the pages used to form
the groups (.56–.76, against .42–.77). Two pages from the same record fell in the same core group 46% of the time, against
24% for pages from different records, so many books contain more than one kind of clue.

## Model performance

Test-book averages over five training draws. *Democracy* pages are under 1% of test pages.

| Model | Average precision | ROC AUC |
|---|---:|---:|
| SVM | .177 | .918 |
| Elastic net | .175 | .906 |
| XGBoost | .172 | .908 |
| Naïve Bayes | .079 | .851 |

These are not comparable with v6's scores, because the training pages were sampled differently (see the protocol).

## Reproduce it

The cluster stages need v6's page data on Rāpoi, which is on temporary scratch. The run folder is
`diversity-trial-20261222`, with read-only links to the v6 pilot and v4 folders. They used 1.0 CPU-hour, at 91% efficiency.

| Step | Where | Command |
|---|---|---|
| Synthetic check | Local | `Rscript diversity/test.R` |
| Resource table | Local | `Rscript diversity/schedule.R` |
| Fit models and record evidence | Rāpoi | `bash diversity/submit.sh evidence 1860` |
| Pages without *democracy* | Rāpoi | `bash diversity/submit.sh background 1860` |
| Cluster and compare | Local | `Rscript diversity/trial.R` |
| Stricter checks, core groups, held-back pages | Local | `Rscript diversity/extra.R` |
| Transfer test | Local | `Rscript diversity/transfer.R` |
| Reprints and known groups | Local | `Rscript diversity/audit.R` |

Copy `results/` to `exports/diversity-20261222/results/` before the local steps. Page-level files stay there. Aggregate tables
are in `data/diversity_20261222/`.
