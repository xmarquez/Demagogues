# Predicting authority, authoritarian and authoritarianism

23 December 2026. [Open the word explorer](docs/index.html#view-authoritarianism) · [Code and reproduction](authority/README.md) · [Tables](data/authority_20261223/) · [The same study for democracy, liberty and freedom](DEMOCRACY_V5.md)

## What was done

The four readers of [v5](DEMOCRACY_V5.md) (elastic net, linear SVM, naïve Bayes, XGBoost) were fitted to three new words, with the same sampling rules, five training draws per decade and tuning. Rerunning one published *liberty* decade (the 1780s) with the new code gave back every score and word weight.

- **Books.** Every English volume in the frozen catalogue that contains the word, from a [scan of 6.8 million volumes](authority/README.md#results-of-the-two-scans). The first three words used HathiTrust's search, which missed about 5% of such volumes. Dates are catalogue dates, as before.
- **Labels.** *Authority* and *authoritarianism* count as nouns. *Authoritarian* counts as an adjective or a noun. Capitalised plurals (*Authoritarians*, tagged NNPS) are not counted.
- **Decades.** Used when at least 100 books per training draw were available, a rule set before any model was fitted. *Authority* has all 32 decades, *authoritarian* 11 (from the 1910s) and *authoritarianism* 10 (from the 1920s). The words are older than that. The books containing them are too few to model.
- **Related words.** The exact word is always hidden. Every model was also refitted with all words starting *authorit-* hidden. Compounds such as *nonauthoritarian* remain.

## What the readers rely on

These patterns were noticed after looking at the results, so they are exploratory. Each decade has 20 lists of the top 50 words, from four readers and five draws. The lists share books and are not independent trials.

**Authoritarianism begins among religious words, passes through psychology, and ends up with regimes.** Lists containing each word, out of 20, with related words hidden:

| | 1920s | 1930s | 1940s | 1950s | 1960s | 1970s | 1980s | 1990s | 2000s | 2010s |
|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| *rationalism* | 19 | 4 | 0 | 9 | 7 | 1 | 1 | 0 | 1 | 0 |
| *church* | 14 | 13 | 17 | 15 | 14 | 1 | 4 | 2 | 4 | 1 |
| *fascism* | 0 | 17 | 18 | 18 | 14 | 17 | 13 | 18 | 16 | 6 |
| *personality* | 0 | 0 | 0 | 16 | 20 | 20 | 20 | 20 | 20 | 20 |
| *prejudice* | 0 | 0 | 0 | 4 | 20 | 16 | 11 | 11 | 12 | 12 |
| *regimes* | 0 | 0 | 0 | 0 | 1 | 5 | 16 | 20 | 20 | 20 |
| *democratization* | 1 | 0 | 0 | 0 | 0 | 0 | 1 | 12 | 18 | 16 |
| *democracy* | 13 | 16 | 20 | 20 | 20 | 20 | 20 | 20 | 20 | 20 |

- The psychological words arrive with *The Authoritarian Personality* (1950). *Adorno* is on 12 to 19 lists a decade from the 1950s to the 2000s, and *scale* on 18 or 19 in the 1950s to 1970s. Page counts can't separate the idea from citations of that book.
- The 1920s rest on 150 books per draw and 105 positive test pages. Treat the religious beginning as a lead to follow in the texts.

**Authoritarian moves from liberty to regimes.** With related words hidden, *liberty* is on 14 or 15 of 20 lists from the 1910s to the 1930s, 8 in the 1940s, and none after. *Fascism* and *totalitarian* are on every list in the 1930s. *Regime* is on at least 19 in every decade from the 1930s, and *regimes* on 15 from the 1930s to the 1960s and on all 20 since. *Personality* is on all or nearly all lists from the 1950s to the 1990s. *Democratic* is on all 20 from the 1930s.

**Authority keeps its own company.** *Power* is on all 20 lists in all 32 decades. *Democracy* and *freedom* are on none in any decade, and *liberty* on two lists in total. *Divine* is on 15 to 20 lists in most decades from the 1770s to the 1860s and at most three from the 1900s. *Local* is on none before the 1880s and at least 19 from the 1900s to the 2000s. *Responsibility* reaches 18 or more from the 1940s to the 1990s.

- Part of the modern list comes from the names of public bodies. *Tennessee* is on 15 lists a decade from the 1930s to the 1980s (the Tennessee Valley Authority), with *housing*, *transit* and *port* beside it. Those pages say little about the concept.

**Links with democracy run mostly one way.** *Democracy* is among the strongest clues to *authoritarian* and *authoritarianism*. In the other direction, *authoritarian* is on 5, 9, 9 and 14 of *democracy*'s lists in the 1980s to 2010s and almost none before. *Authority* is on 3 to 14 of *democracy*'s lists each decade up to the 1840s and none from the 1850s. *Democracy*'s books came from a different source, so compare these with care.

## How well the readers do

Mean average precision over the six decades with 3,000 training books for all three words (1950s to 2000s). It depends on how common the word is, so compare readers within a row only.

| Word | Positive pages | Elastic net | Linear SVM | Naïve Bayes | XGBoost |
|---|---:|---:|---:|---:|---:|
| *Authority* | 4.78% | .255 | .241 | .224 | .253 |
| with related words hidden | | .248 | .235 | .222 | .245 |
| *Authoritarian* | 1.09% | .166 | .148 | .112 | .160 |
| with related words hidden | | .146 | .133 | .105 | .139 |
| *Authoritarianism* | 0.63% | .104 | .097 | .060 | .100 |
| with related words hidden | | .079 | .080 | .053 | .073 |

*Authoritarianism* leans most on its relatives, *authority* hardly at all.

## Limits

- **Elastic net in the thinnest decades.** The usual 65-value search ended on its last value in *authoritarian* 1910s and 1920s and *authoritarianism* 1920s, and also in the 1930s with related words hidden. Decades with fewer than 3,000 training books were therefore searched until `glmnet` stopped by itself, using calibration books only. That changed the choice in those four decades and nowhere else. In them 9 of 265 fits (18 with related words hidden) still end on the last value, because by then the model fits its training pages almost perfectly. Rely on what the other readers confirm there. This decision came after seeing the first results.
- **XGBoost's ceiling.** 41 of 265 fits used all 600 trees (50 with related words hidden), all for *authority* and mostly before 1890. The *democracy* study had the same limit and reached it in 18 of 160 fits. More trees might improve those fits a little.
- **Early books.** A few volumes are misdated in the catalogue, which matters most where books are few.
- A word on the page doesn't show what the author meant by it or whether they approved. Changes in genre, in what was collected and in scanning are rival explanations for every trend here.

## Checks

- Usable and positive page counts for all 487,856 chosen volumes agree with the separate scan. For *authoritarian*, the scan counts adjectives and nouns separately, so the check is that the total falls in the range they allow.
- No catalogue record has two roles within a decade or appears in two decades for the same word.
- The website check steps through 2,306 combinations (all six words) of word, decade, reader and word type and compares what is shown with the tables.
