## Does conditioning change the predictors?

The ten terms are *Marx, Aristotle, Tocqueville, liberty, freedom, equality, class, socialism, education* and *church*. We used the 1860s, 1900s, 1920s, 1940s, 1970s and 1990s. Only two bibliographic records supplied a page mentioning both Marx and democracy in the 1860s. We report that combination as unavailable. The other 59 combinations met the [feasibility thresholds](../DEMOCRACY_V3.md) in the first 60/20/20 split of the training pool. All volumes for a record stay together.

We asked whether knowing the context helps a model rank pages *within that context*. The model trained on Marx pages, for example, competes against three alternatives on exactly the same unseen pages mentioning Marx. Every model is an elastic-net logistic regression. The target and conditioning word are hidden. A second pass also hides every word beginning with `democra`, holding pages and splits fixed.

| Where the model learned its word weights | Mean AP | Mean AP after family removal |
|---|---:|---:|
| Pooled pages, with term-by-word interactions | .429 | .409 |
| Only pages mentioning the term | .426 | .405 |
| Pooled pages, with shared word weights | .424 | .403 |
| Only pages without the term | .334 | .307 |

**Training only within the context made little difference overall.** The separate classifier beat shared weights in 27 of 59 comparisons, with a mean improvement of .0021. After family removal it did so in 23, with a mean improvement of .0020. It beat the interaction model in only 15 of 59 cases in the main comparison.

**Letting some weights change with the context helped slightly.** The interaction model improved on shared weights in 49 cases, by .0057 on average, and in 48 after family removal, by .0060. The model trained only on pages without the term did worse than shared weights in all 59 cases, so pages from the context do carry useful information.

*Tocqueville* was the clear exception. Its separate classifier gained .0344 on average, and the interval lay above zero in four of six decades. *Equality* gained .0102. The separate classifier did worse than shared weights on average for *church* (−.0123), *class* (−.0068), *education*, *Marx*, *socialism* and *liberty*. In the 1860s, using only Aristotle pages reduced AP by .061. These results suggest a case for choosing conditional models selectively.

### Marx in the 1970s

Of 7,997 unseen pages mentioning Marx, 613 contained the noun *democracy*. Those positives came from 226 bibliographic records. Average precision was .263 using weights learned on pages without Marx, .310 with shared weights, .313 with interactions and .300 with the separate Marx model. The separate model scored .010 below shared weights, with a paired test-record bootstrap interval of −.026 to +.004, so the direction is uncertain.

After excluding the whole democracy family, the strongest positive predictors for Marx included *dictatorship, socialism, equality, participation* and *political*. The strongest positive interactions were harder to interpret. They began with *experience, Schumpeter, certain* and *London*, with *dictatorship* sixth. On Aristotle pages the strongest positive interactions included *oligarchy, state, Athens* and *aristocracy*. On education pages *Dewey* stands out. These are associations conditional on a word appearing somewhere on the page. They do not identify what the author thought of Marx or whether the words appeared in the same sentence.

Tocqueville warrants special scrutiny. Its high AP coincides with many positive pages and with predictors such as *America, vol, York* and *ed*. References to a book title and bibliographic material could be contributing to the apparent conceptual pattern.

### What the comparison controls

The two training arms have equal positive and negative page counts. Each pooled model sees both arms. The context indicator allows different intercepts in the pooled models. The interaction model also allows each coefficient to change with context. We select penalties on separate calibration pages mentioning the term and keep all eligible context pages in the test records. The first search tried 28 penalties and chose the weakest in almost every case, which held the pooled models back more than the separate one. The results here come from a [longer search](../penalty/README.md) that adds 24 weaker penalties. The shared model still chose the last penalty in 7 of 59 cases, so it might improve a little more. Positive and negative examples can come from different books, so genre and publication mix remain possible explanations.

For each pair, the site reports a 95% percentile interval from 250 paired bootstrap samples of test records. In the main comparison 6 intervals for the separate model lay entirely above zero and 17 below it. For the interaction model, 29 lay above and one below. The models stay fixed when resampling. The intervals omit training variability and multiple-testing adjustments. Contexts can overlap and the 59 comparisons share books. AP depends on prevalence and the conditional sample differs from the general study, so compare methods within a term and decade.

[Exact-word scores](../data/corrected_20261222/conditional.csv) · [Family-masked scores](../data/corrected_20261222/masked.csv) · [Design counts](../data/v4_20261221/design.csv) · [Word weights](../data/corrected_20261222/context_words.csv) · [Masked word weights](../data/corrected_20261222/masked_words.csv) · [Original tables](../data/v4_20261221/)
