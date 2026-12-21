## Does conditioning change the predictors?

The ten terms are *Marx, Aristotle, Tocqueville, liberty, freedom, equality, class, socialism, education* and *church*. We used the 1860s, 1900s, 1920s, 1940s, 1970s and 1990s. Only two bibliographic records supplied a page mentioning both Marx and democracy in the 1860s. We report that combination as unavailable. The other 59 combinations met the [feasibility thresholds](../DEMOCRACY_V3.md) in the first 60/20/20 split of the training pool. All volumes for a record stay together.

We asked whether knowing the context helps a model rank pages *within that context*. The model trained on Marx pages, for example, competes against three alternatives on exactly the same unseen pages mentioning Marx. Every model is an elastic-net logistic regression. The target and conditioning word are hidden. A second pass also hides every word beginning with `democra`, holding pages and splits fixed.

| Where the model learned its word weights | Mean AP | Mean AP after family removal |
|---|---:|---:|
| Only pages mentioning the term | .389 | .367 |
| Pooled pages, with term-by-word interactions | .372 | .346 |
| Pooled pages, with shared word weights | .370 | .344 |
| Only pages without the term | .306 | .276 |

**The separate classifier trained within the context beat shared weights in 56 of 59 comparisons.** This held under each removal rule. In the main comparison it also beat the interaction model in 54 of 59 cases. Its mean improvement over shared weights was .0191. The interaction model improved on shared weights in 56 cases too, but its mean improvement was only .0024. The relatively high penalty on interactions may explain part of this difference.

The largest average gains for a separate classifier were for *socialism* (+.0346), *equality* (+.0309) and *Tocqueville* (+.0299). The gains for *church* (+.0013) and *class* (+.0037) were much smaller. In the 1860s, using only Aristotle pages actually reduced AP by .046. These results suggest a case for choosing conditional models selectively.

### Marx in the 1970s

Of 7,997 unseen pages mentioning Marx, 613 contained the noun *democracy*. Those positives came from 226 bibliographic records. Average precision was .255 using weights learned on pages without Marx, .279 with shared weights, .280 with interactions and .295 with the separate Marx model. The estimated advantage of separate over shared weights was .016, with a paired test-record bootstrap interval of +.002 to +.024.

After excluding the whole democracy family, the strongest positive predictors for Marx included *dictatorship, socialism, political, freedom* and *equality*. The strongest positive interactions included *dictatorship* and *socialism*. On Aristotle pages the strongest positive interactions included *oligarchy, Athens* and *government*. On education pages *Dewey* stands out. These are associations conditional on a word appearing somewhere on the page. They do not identify what the author thought of Marx or whether the words appeared in the same sentence.

Tocqueville warrants special scrutiny. Its high AP coincides with many positive pages and with predictors such as *America, vol, York* and *ed*. References to a book title and bibliographic material could be contributing to the apparent conceptual pattern.

### What the comparison controls

The two training arms have equal positive and negative page counts. Each pooled model sees both arms. The context indicator allows different intercepts in the pooled models. The interaction model also allows each coefficient to change with context. We select penalties on separate calibration pages mentioning the term and keep all eligible context pages in the test records. Positive and negative examples can come from different books, so genre and publication mix remain possible explanations.

For each pair, the site reports a 95% percentile interval from 250 paired bootstrap samples of test records. In the main comparison 34 intervals for the separate model lay entirely above zero and one below it. The models stay fixed when resampling. The intervals omit training variability and multiple-testing adjustments. Contexts can overlap and the 59 comparisons share books. AP depends on prevalence and the conditional sample differs from the general study, so compare methods within a term and decade.

[Exact-word scores](../data/v4_20261221/conditional.csv) · [Family-masked scores](../data/v4_20261221/masked.csv) · [Design counts](../data/v4_20261221/design.csv) · [Word weights](../data/v4_20261221/context_words.csv) · [Masked word weights](../data/v4_20261221/masked_words.csv)
