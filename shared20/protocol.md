# Shared books, 1820s to 2010s

Frozen 22 December 2026 before fitting the extension. The six v6 decades are exploratory anchors. Their results and the separate-workset series were already known. This is a prospective check on additional decades, not an independent replication of the whole study.

## Questions in order

1. In books matching all three searches, is the vocabulary predicting democracy relatively closer to that predicting freedom in later decades? For each matched training draw, subtract JS(democracy, freedom) from JS(democracy, liberty), using Jensen–Shannon divergence in bits on positive coefficient shares by spelling. Positive values favour freedom. Average within decade, then give each decade equal weight. The primary contrast is the mean for the new decades from 1950 onwards minus the mean for the new decades through 1930. A positive contrast and positive later mean support the proposed shift. Report both means, every decade and the fraction positive. Check the sign after dropping each decade in turn.
2. Describe timing with the 1910s, 1920s, 1930s, 1950s and 1960s against the observed 1900s and 1940s. Is the 1940s value exceptional? Do not fit a post-hoc breakpoint or infer wartime causation.
3. Does JS(liberty, freedom) increase between the same early and late sets of new decades? How often are these still the closest pair? Report separately from discrimination on exclusive pages.

## Fixed comparisons

- Hold out the 79,429 distinct catalogue records selected for v6. Process only 1820, 1840, 1850, 1870, 1880, 1890, 1910, 1920, 1930, 1950, 1960, 1980, 1990 and 2010 in ascending order, excluding previously selected records. Use the archived v6 selection algorithm, seeds, eligibility, noun labels, three samples, record roles and background weights. Freeze membership before checking the cache. No substitution or pre-1820 windows.
- Per sample and decade use five draws of 1,500 records, a fixed 120 for calibration and 200 for test. Keep the original six designs and corrected 75-penalty models intact. Use the v6 refit settings (alpha 0.1, up to 75 penalties, calibration AP, training-only PPMI and 30,000 word/tag features). Retain exact, target-family, all-three and exclusive pair fits and both transfer scopes.
- Primary analysis hides all three exact spellings. First check the pilot with an additional common mask hiding the union of all three v6 families in every one-vs-rest fit. Carry this sensitivity through the extension when it passes the technical checks (all families absent, viable fits and nonempty positive profiles), regardless of direction. Pair discrimination and transfer remain on their original mask.
- Compare cosine and top-50 overlap in the opposite subtraction order so positive still favours freedom. Compare 20 ordered different-draw pairings and 10 unordered within-noun pairings per sample and decade, aligning spellings with absent weights set to zero. Use these to assess dependence on training composition. Draws may overlap and share test books. They do not supply independent error bars.
- Repeat for the democracy search and the union as secondary checks. Flag union democracy results for sparse support (under 150 positive test pages) and all fits selecting the last penalty. Show the effect of omitting sparse decades. Record convergence, label support, held-out metrics and book counts. Treat the thin 2010s collection cautiously. No inferential claims from the 5 draws or 3 overlapping samples.

## Separation

Use a fresh Rāpoi directory, with the pilot and reader runs as inputs only. No diversity jobs or changes to their files. Keep IDs, page data, model objects and schedules private except for aggregate resource settings. Publish only aggregate tables in the local site. Record deviations separately.
