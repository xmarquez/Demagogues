# Possible corrections to the paper draft

Started 23 December 2026. These are suggestions for [The Vector Space of Democracy](../Paper/The_Vector_Space_of_Democracy.qmd).
**Nothing here has been changed in the draft.** Line numbers are from the version of 6 July 2026, so search for the quoted words if
they have moved.

This isn't a full review. It lists claims checked so far. For unfinished sections and other known problems, see
[Questions from the earlier draft](README.md#draft) and items M3, M4 and W1–W3 of the
[improvement plan](../IMPROVEMENT_PLAN.md).

**Two sets of results.** Don't mix their numbers:

- **July run:** the `targets` pipeline, stored in `_targets` and run on 8 July 2026. The draft's tables read it. It didn't keep books
  apart when splitting pages.
- **Newer studies:** the standalone studies behind the website, which do keep books apart.

## Contradicted by the July run

The draft's tables are filled in when it is rendered, so these sentences may disagree with the tables beside them.

### 1. PPMI is best for naïve Bayes (line 239)

> "Best results are obtained with the use of PPMI weighting"

The old comparison was faulty: every model was tested on PPMI-weighted pages, however it was trained (bug B8 in the improvement
plan). With that fixed, naïve Bayes does best on plain counts. Test results on balanced samples:

| Model | Measure | PPMI | TF-IDF | Counts |
|---|---|---:|---:|---:|
| Naïve Bayes | ROC AUC | .699 | .709 | **.802** |
| | Kappa | .216 | .216 | **.293** |
| Logistic regression | ROC AUC | **.799** | .788 | .788 |
| | Kappa | **.305** | .288 | .287 |
| SVM | Kappa | .248 | **.250** | .244 |
| XGBoost | ROC AUC | .798 | **.834** | .833 |
| | Kappa | .310 | **.353** | .352 |

*Exception:* tested on all pages instead of a balanced sample, naïve Bayes has a higher kappa with PPMI (.158 against .123), but a
lower ROC AUC (.807 against .825).

**Possible wording:** "The best weighting depends on the model. PPMI helps logistic regression slightly, while naive Bayes and
boosted trees generally do better without it."

### 2. XGBoost with PPMI predicts best (line 270)

> "the gradient-boosted decision tree models trained on PPMI-weighted data offered the best predictive performance"

XGBoost still has the best kappa and ROC AUC, but with counts or TF-IDF, not PPMI (table above). Logistic regression has slightly
higher accuracy on the balanced samples.

### 3. Performance falls greatly after 1830 (lines 270 and 330)

> "performance declines greatly after 1830" · "predictive performance decreases around 1830"

The July run shows a slow decline, not a sharp drop. Mean ROC AUC on balanced samples is .79 for the 1700s–1820s and .77 for the
1830s–2010s, and it goes from .81 in the 1820s to .79 in the 1830s. In the newer studies the 1830s are among the best decades.

The draft also reads the drop as "a more heterogeneous context for the concept". Performance can change for other reasons, such as
how common the word is, the number of books and scanning quality. This claim needs a direct measure of variety.

### 4. Marxist texts are predicted best (line 255)

> "Models trained on the sample of Marxist texts had the best predictive performance"

The stored July run has only the "All volumes" sample. The Marxist and fiction rows would be missing from the table, so this can't be
checked without another run. The newer study of pages that mention *Marx* is a different experiment and doesn't support or refute it.

### 5. No tuning was done (line 270)

> "No parameter tuning was done (recommended defaults were used for all three algorithms)"

XGBoost's settings were tuned in July and are now depth 6 and learning rate .05. [Appendix B](../Paper/Appendix_Methods.qmd)
already describes this.

## Needs qualifying, given the newer studies

### 6. Readers differ "even if their predictive performance is similar" (abstract and line 47)

True of three readers, but not naïve Bayes. Average precision for *democracy*, 1830s–2010s: XGBoost .270, elastic net .264, SVM .258,
naïve Bayes .160 ([table](../data/corrected_20261222/common.csv)).

**Possible wording:** "even when their predictive performance is similar", with a sentence saying that naive Bayes predicts less well
but usefully describes the common vocabulary around the word.

### 7. Top features are "reasonably stable ... under any model" (line 330)

This works against the paper's own argument that models are different readers. Trained on the same books, naïve Bayes and the elastic
net share on average 15 of their top 50 words, and the SVM and XGBoost share 34. A small core is shared by all four, including
*democratic, people, political, government* and *equality*. (Counted from the
[top-50 lists](../data/corrected_20261222/rankings.csv), 1830s–2010s.)

### 8. Weights measure "the strength of the association" for every model (lines 330–334)

- **XGBoost's importance has no sign.** A high-ranking word may point away from *democracy*.
- **Making weights sum to 1 doesn't make them comparable across models.** Compare trends within a model, not levels between models.
- **The combined weights (line 378)** average across models, so they inherit both problems and hide differences between readers.

## Worth adding

- **What a reader is.** The draft puts differences down to biases, settings and loss functions. Word weighting and the way a list is
  made matter too. For example, ranking naïve Bayes words by the ratio of their frequencies, not the difference, gives an almost
  completely different top 50.
- **Which weighting each reader uses, and why.** In the newer studies the elastic net and SVM use PPMI, naïve Bayes uses log counts
  and XGBoost uses raw counts. The study of specific contexts records only whether a word is present.
- **Evidence for PPMI in the linear models.** It scored higher than presence/absence and raw counts for the
  [elastic net](../data/pilot_20261220/models.csv) (.242, .231 and .186) and the [SVM](../data/v3_20261220/screenS.csv) (.203, .200 and
  .193). The first test was a small pilot whose penalty search stopped too early. Call PPMI a reasonable choice, not a proven best.
