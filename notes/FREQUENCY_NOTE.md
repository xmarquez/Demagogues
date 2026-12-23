# The frequency of *democracy*: redrawn figures and a revised passage

Drafted 24 December 2026 for "Descriptive Statistics: The frequency of democracy" in
[the paper](../Paper/The_Vector_Space_of_Democracy.qmd). **The paper has not been changed.**

## Why the figures need redrawing

The two figures (`fig-percentTextsDemocracy` and `fig-wordsPerMillionDemocracy`) use Bookworm results saved by the pipeline. The queries set
no language, so the rates are out of books in **every** language, while the text describes "English-language books".

- **Levels are too low,** by about half for most of the period.
- **Growth is exaggerated.** English rises from under 20% of dated volumes in the early 1700s to over 60% in the 1910s, so part of the early rise in
  the figures is a change in languages.
- **1817 is a false spike.** Bookworm has 4,428 volumes with the word that year and the [corpus index](../corpus/README.md) has 468. They are
  probably misdated.

The counts themselves agree: from 1800 to 2009 the yearly number of volumes with the word correlates at .997 between the two sources. Bookworm no longer
answers queries, so the old figures can't simply be corrected at the source.

## Redrawn figures

Blue is new. Grey is the draft's data, for comparison only, and would be dropped from the published version. Thick lines are eleven-year averages,
weighted by the size of each year, and the thin line shows single years. Shading is the draft's.

![Percentage of English-language books that use "democracy"](../data/frequency_20261224/percent_of_books.png)

![Uses of "democracy" per million words](../data/frequency_20261224/per_million_words.png)

**Suggested captions**

> Percentage of English-language books in the HathiTrust corpus that use the word "democracy", 1700–2009. The thin line shows single years and the thick
> line an eleven-year weighted average. Serials are excluded. Shaded areas denote major wars and revolutions [as in the draft].

> Uses of "democracy" per million words in English-language books in the HathiTrust corpus, 1700–2009. [As above.]

## What changes in the text

| The draft says | The index shows |
|---|---|
| Frequency "increases slowly throughout the 18th century" | No clear trend before the late 1780s. Ten books supply a quarter to three-quarters of all uses in each decade before 1780, mostly editions of authors such as Harrington, Pufendorf and Montesquieu |
| A sharp jump around the French Revolution, then "relatively stable" | A peak in the 1790s, then a fall. Uses per million return almost to the level of the 1780s. The share of books stays somewhat higher |
| A step-jump from the Jacksonian and Chartist period until 1848 | Supported. The rise starts in 1835, and the 1850s are a little higher than the 1840s |
| "Relatively stable" until the First World War | A dip in the 1870s, then a steady climb from the 1880s |
| An increase at the First World War, then a sharp decline "until the eve of the Second World War" | The increase is concentrated in 1917–19. The decline is over by the mid-1920s, usage is flat until about 1932, and it then rises for six years *before* the war |
| "The end of the Second World War brings another sharp jump" | The high point is 1941–43, depending on which books are counted, and usage falls from 1944. Bookworm agrees: its peak is 1942 |
| A decline "until the end of the Cold War" | The low point is around 1977–85. The rise starts by 1986, before the Cold War ends |

## Revised passage

Replaces the two paragraphs from "The frequency of 'democracy' in English-language books increases slowly…" to "…something to be emulated".

> The frequency of "democracy" in English-language books shows no clear trend for most of the 18th century, when the word
> appears in fewer than one book in ten and a handful of works of political theory account for many of its uses. It rises
> sharply around the time of the French Revolution: about 9% of books from the 1780s use the word, and more than 15% of those
> from the 1790s. But this first rise does not last. By the 1800s the word is used little more often, relative to the size of
> the corpus, than it had been before the Revolution, though it now appears in a somewhat larger share of books. A more
> lasting increase begins in the mid-1830s, in the age of Jackson in the USA and in the years between the Reform Act and
> Chartism in the UK, and continues into the 1850s. After a dip in the 1870s, usage climbs steadily up to the First World War.
> Two peaks follow. The first comes at the end of the First World War, in 1918 and 1919, and subsides within a few years. The
> second begins to build in the mid-1930s, well before the Second World War, and reaches its height between 1941 and 1943.
> Usage then declines until about 1980, and rises again from the mid-1980s, before the end of the Cold War. By 2008 the word
> is more frequent, and used in a larger share of books, than in any earlier year.
>
> These patterns make good historical sense. It is unsurprising to see more use of the term after the French Revolution
> reintroduced the concept into common discourse, although the brevity of that rise is striking, and it is perhaps a bit
> surprising that we do *not* see a similar increase with the American Revolution. This may have more to do with the
> characteristics of the corpus, which has many fewer books from the 18th century than from the 19th. The age of Jackson and
> the Chartist period are both periods of democratic experimentation, when democracy shed some of its negative connotations
> (as we shall see in more detail later). In the 20th century, the timing suggests that "democracy" was most salient when it
> was contested: usage rises with the crises of the 1930s and peaks during the Second World War rather than after the victory
> of the democracies. Its rise at the end of the century is different, since it continues for two decades after the end of the
> Cold War, when democracy appeared as something to be emulated [@gunitskyAftershocksGreatPowers2017].

**For you to decide**

- "Most salient when it was contested" is my reading, not a result. Frequency shows that the word was used more, not why. The draft's point about victorious
  powers still fits 1918–19.
- Check that the Gunitsky citation still supports the sentence it is now attached to.
- The sentence after this passage, on other languages, says they "also show peaks after the First and Second World Wars". For English, the second peak is
  during the war.

## Numbers

English books, from the index. "Draft" is Bookworm in all languages.

| Decade | Books | Use the word | Draft | Uses per million | Draft |
|---|---:|---:|---:|---:|---:|
| 1700s | 875 | 8.5% | 1.9% | 3.2 | 0.7 |
| 1710s | 1,066 | 6.4% | 1.2% | 1.8 | 0.2 |
| 1720s | 1,386 | 5.8% | 1.1% | 1.5 | 0.2 |
| 1730s | 1,608 | 7.3% | 2.0% | 2.1 | 0.4 |
| 1740s | 1,776 | 6.2% | 2.2% | 1.6 | 0.4 |
| 1750s | 2,707 | 8.6% | 2.5% | 3.2 | 0.6 |
| 1760s | 3,392 | 7.4% | 2.7% | 1.7 | 0.5 |
| 1770s | 4,483 | 8.3% | 3.0% | 2.9 | 0.7 |
| 1780s | 5,214 | 8.9% | 2.9% | 3.1 | 0.8 |
| 1790s | 7,934 | 15.5% | 7.4% | 5.7 | 2.6 |
| 1800s | 18,175 | 12.5% | 6.7% | 3.5 | 1.8 |
| 1810s | 25,014 | 11.6% | 10.6% | 2.9 | 3.1 |
| 1820s | 37,349 | 12.0% | 6.2% | 3.8 | 1.6 |
| 1830s | 51,194 | 14.5% | 8.6% | 5.2 | 3.2 |
| 1840s | 63,420 | 17.7% | 10.2% | 7.5 | 5.2 |
| 1850s | 93,475 | 18.3% | 10.6% | 8.5 | 4.2 |
| 1860s | 96,822 | 16.5% | 8.9% | 9.1 | 3.6 |
| 1870s | 112,585 | 16.6% | 8.9% | 7.2 | 4.1 |
| 1880s | 156,835 | 17.8% | 9.6% | 8.5 | 3.5 |
| 1890s | 232,177 | 17.8% | 10.8% | 10.1 | 4.5 |
| 1900s | 319,812 | 19.1% | 11.8% | 11.6 | 5.2 |
| 1910s | 351,074 | 23.1% | 17.0% | 21.4 | 11.5 |
| 1920s | 228,765 | 25.7% | 17.0% | 27.0 | 11.3 |
| 1930s | 182,959 | 24.5% | 15.1% | 29.8 | 11.1 |
| 1940s | 195,518 | 29.8% | 20.5% | 48.2 | 22.7 |
| 1950s | 284,834 | 24.9% | 16.5% | 36.0 | 14.0 |
| 1960s | 496,041 | 24.3% | 14.1% | 33.2 | 11.9 |
| 1970s | 672,325 | 20.3% | 13.4% | 25.2 | 10.9 |
| 1980s | 714,610 | 19.4% | 12.8% | 23.7 | 10.7 |
| 1990s | 675,407 | 23.0% | 15.4% | 36.2 | 16.4 |
| 2000s | 438,823 | 29.5% | 18.5% | 53.3 | 20.9 |

**Does the choice of books matter?** Using only high-confidence dates changes nothing important, except that the wartime peak is in 1941, not 1943. Using all 8.7 million English volumes, serials included, keeps the 1790s
peak, the 1835 step, the 1870s dip and the 20th-century turning points, with two differences:

- The 1840s, 1850s and 1860s fall slightly (8.6, 8.2 and 7.7 per million) instead of rising. "Continues into the 1850s" holds for books only.
- The 2000s (37 per million) don't pass the 1940s (39).

## Limits

- The figures describe the books HathiTrust's libraries hold and scanned, not everything published. The mix of subjects and countries changes over time, and
  that is a rival explanation for any trend here.
- There are few books before 1790 (under 1,100 in some decades), so treat single years and small changes then as noise. The
  figures stop at 2009 because the collection has few later books.
- Eleven-year averages, the span the draft uses, widen and lower the peaks. Dates in the text above come from single years.
- "Words" include numbers and punctuation. Reprints count as new books, and spellings other than *democracy* aren't counted.
- The figure for other languages wasn't checked. It uses separate totals for each language, so it shouldn't have the language problem, but it may share the
  misdated volumes.

## Reproducing this

[corpus/frequency.R](../corpus/frequency.R) makes the figures and [frequency.csv](../data/frequency_20261224/frequency.csv), which has every
year for all four series.
