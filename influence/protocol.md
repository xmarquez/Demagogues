# Protocol: which authors and books on democracy were named and reprinted

**Frozen 22 December 2026,** after the author's [decisions](#decisions) and before extracting any data. List every later change in
the last section, including settings fixed on the discovery works.

## Questions

1. **Named.** Which authors are named on pages about democracy more than elsewhere in the same books, how widely, and for how
   long?
2. **Reprinted.** Which books with a lot to say about democracy kept being reissued, compared with similar books?
3. **Together.** Are the authors who are named also the ones who are reprinted, and which comes first?

Being named and being reprinted are two signs of influence. Neither shows that later writers took up a book's language. That is
step 6 of the [diversity plan](../notes/DIVERSITY_PLAN.md), which can use this study's results as test cases.

## What we already know

These results prompted the study, so they can check the method but can't count as new findings.

- **Names in the saved models.** In the top-50 lists for *democracy*, Tocqueville appears from the 1830s on, with a dip in the
  1930s. Lecky appears in the 1890s–1900s, Webb from the 1900s, Dewey from the 1910s and Schumpeter from the 1940s. I also looked
  up about 40 other names, including Whitman, Croly, Dahl, Bryce, Mill and Marx.
- **Editions.** A rough grouping of the 2023 catalogue gives 2.97 million works with a named author. 91.4% have one dated
  edition, 2.6% have three or more, and 1.6% were reissued 30 or more years after the first. *Democracy in America* has 41,
  dated 1838 to 2010.
- **Names and reprints can come apart.** I found no edition of *Democracy in America* dated in the 1910s or 1920s, but
  Tocqueville is in all five elastic-net lists for both decades.

## Books

Use every eligible English volume in the 2020.03 release, once the [full download](../authority/README.md) is finished: 6,825,063
volumes in 4,263,690 catalogue records. Earlier studies used samples of up to 3,000 training books, too few to follow most
authors.

- **Decades.** 1800s to 2010s. Before 1800 there are few books, and the lower-case rule below may fail because nouns were often
  capitalised. Treat the 1800s–1820s and 2010s as tentative.
- **If the download stops early,** use the finished bands. They follow a random order, so they are still a random sample.

### Works, editions and copies

| Term | Meaning |
|---|---|
| **Work** | Same author (surname, first given name) and same title, ignoring subtitles, translators and editors |
| **Edition** | A different publisher or year within a work |
| **Copy** | Another digitised volume of the same catalogue record and volume number |

- Records without an author stay separate. A serial counts as one work per decade.
- Titles vary. *Democracy in America* also appeared as *The Republic of the United States of America*. So also link two works by
  the same author when at least half the *democracy* pages of the shorter one nearly match pages in the other. Start from
  the 1860s trial's rule (cosine over .8 on less common words).
- **First date.** Use the earliest edition in the catalogue. Flag works whose first held edition is more than ten years after
  the author's death, because the real first edition is probably missing.

### Discovery and confirmation

Assign 20% of works at random to **discovery** and the rest to **confirmation**, keeping all editions of a work together. Settle
name lists and cut-offs on the discovery works, record them here, then run confirmation once. Many of these books were used in
earlier studies, so this checks the names found, not the whole project.

## Pages

Use the existing page rules: English, at least three sentences, body text only.

- **Main label:** the page has the noun *democracy* in **lower case**.
- **Second label:** the noun in any case, as in the earlier studies.

**Why lower case.** Citing *Democracy in America* would otherwise make a page count automatically, which favours authors with the
word in a title. "The Democracy" was also a name for the Democratic Party. In a test on 181 training volumes, lower case appeared
on 49% of *democracy* pages in the 1860s, 59% in the 1900s and 83% in the 1950s. The sample is small and a few books dominate it,
so expect these shares to change.

**What it misses.** Some bibliographies print titles in lower case (*Industrial democracy*). So repeat the analysis without:

1. pages that have an author's name and every other main word of one of their *democracy* titles;
2. listing pages, meaning those with a very high share of numbers and capitalised words (set the cut-off on discovery works).

## Finding names

1. **List.** Take authors with a birth year from the catalogue. An author can be named from the decade they turn 20.
2. **Match.** Look for the surname with a capital letter and a proper-noun tag.
3. **Identify.** Surnames are ambiguous: the catalogue has 57 dated authors called Dewey and 221 Webbs. Accept a match only if some
   page in the book has the surname with that author's given name, both initials, or a main word from one of their titles other
   than *democracy*. If two authors pass, mark it unresolved.
4. **Joint authors,** such as the Webbs, count as one.
5. **Names not on the list.** For each decade, sort the 200 most over-represented capitalised words by hand into author,
   historical figure, place, party or other. Pericles may be an example of democracy, not an influence on it.
6. **Which book?** Credit a particular work when a main word from its title is on the page. Report the rest as "author only".

## Measures

### Named

- **Reach:** of all works in a decade with a *democracy* page, the share that name the author on one. Count each work once, in
  its first decade, and leave out the author's own. Show books *about* the author separately.
- **Focus:** whether the name is more common on *democracy* pages than on other pages **of the same book**. Use a Mantel–Haenszel
  odds ratio across books, with an interval from resampling works. This removes differences between genres.
- **Associated with democracy:** at least ten works name the author on a *democracy* page, and the lower end of the focus
  interval is above 2.
- **Lasting:** still associated 30 or more years after the first edition. **Revived:** associated, then not for at least one
  decade, then associated again.

Rank by reach among associated authors. Don't combine reach and focus into one score.

### Reprinted

Include works with at least ten *democracy* pages that make up at least 5% of their usable pages. A title isn't enough: Henry
Adams's *Democracy* is a novel.

- **Editions:** how many.
- **Life:** years from the first edition to the last.
- **Copies:** how many digitised copies per edition. This is only a weak sign of how many libraries held it.

**Use both editions and life.** *The Irony of Democracy*, a textbook, has seven editions in 26 years. *Democracy in America* has 41
in 172. Many editions in a short life suggests course use. A long life suggests lasting demand.

**Compare with similar works.** For each work, find up to 20 others with a *democracy* page and the same first decade, country and
approximate length. Report its percentile among them. This allows for later books having had less time, and for changes in what
libraries collected. Don't report life for works first issued after 1980.

**Extracts.** Count *democracy* pages that nearly match a page in a work by someone else. These suggest anthologies and long
quotations. Short quotations can't be detected.

### Two ways to date a book

| | A book counts in | Use it for |
|---|---|---|
| **Written** | the decade of its first edition | who was first, and how many writers named an author |
| **In circulation** | every decade with an edition | what was being put in front of readers |

Report reach both ways. An 1890s printing of Tocqueville isn't new thinking in the 1890s, but it is evidence that he was still
being sold. Earlier plans treated reprints only as a dating problem.

### Together

Place each work by reach and by its reprint percentile:

| | Reissued more than similar works | Not reissued more |
|---|---|---|
| **Associated** | Standard work | Known by name or through others |
| **Not associated** | Read but seldom credited | Neither |

Then describe timing: does a rise in reach tend to come before a new edition, or after? This is descriptive and doesn't show
that one caused the other.

## What counts as success

1. **Known cases.** Tocqueville is associated in at least 12 of the 18 decades from the 1840s to the 2010s, Schumpeter in at least 4
   of the 6 from the 1950s to the 2000s, and Lecky in the 1890s or 1900s.
2. **No false alarms.** Within each book, move the *democracy* labels to a different run of pages. Fewer than 1% of names should
   then be associated.
3. **Repeats.** At least 80% of authors associated in discovery are associated in confirmation, and their reach has a rank
   correlation of at least .8.
4. **Right person.** Someone checks 100 matches against HathiTrust page images, and at least 85 are the right author. Only
   out-of-copyright books can be checked this way.
5. **Right work.** Of 100 pairs of records grouped as one work, at least 90 are. Also check 100 pairs that just missed.

Report all five whether or not they succeed. Also report how many associated authors disappear under the two stricter page rules.

## Limits

- **Unnamed influence is invisible here,** as is influence through ideas that became common sense.
- **Being named isn't being approved of,** or read. Lecky may be named by critics.
- **Reprinting is about the whole book,** not what it says about democracy. It reflects price, copyright, courses and publishers.
- **The catalogue shows what libraries kept and scanned,** mostly in the United States. It isn't a record of sales.
- **English only.** Tocqueville is dated from his English editions, and Rousseau's French readers don't appear.

## Extraction

Reading files is the main cost, so it is done in two steps:

| Step | Reads | Saves | CPU-hours, estimated |
|---|---|---|---:|
| **1. Shared scan** | All 6.8 million volumes | For each volume: usable pages, and pages with each target word | 237 |
| **2. Democracy pages** | Only volumes the scan finds with *democracy*, about 1.6 million | See below | about 80 |

**Step 1 belongs to the [authority study](../authority/README.md)** and was already queued on 22 December, to start when the
download ends. It covers *democracy* in any case, so this study uses its results and doesn't change it. It replaces the July
search, which missed about 5% of volumes.

**Step 2 is this study's own.** For each volume it saves:

- the number of usable pages, and of pages with *democracy* in lower case and in any case;
- for every *democracy* page: all its word counts, with case and tag kept;
- for up to four random **comparison pages**: all their word counts, with case and tag kept;
- for the other pages: only the capitalised proper nouns.

The *democracy* pages will also serve the novelty study. Extrapolating from v2's page counts, there are about 10 million.

**Comparison pages** are for the novelty study only. They show whether a book's *democracy* pages are new, or the whole book is.

- They pass the same page rules and have no word beginning *democra-*.
- Choose them with a fixed seed for each volume, so that a rerun picks the same pages. If a volume has fewer than four, keep them all.
- Keep their proper nouns with the other pages' too, so that this study's counts don't change.
- They add at most 6.4 million pages. The files are being read anyway, so expect more storage but little more time.

The estimates come from the first scan (577 CPU-seconds for 4,616 volumes). Step 2 allows for volumes with *democracy* being about
45% longer than average. Test one task and measure its time and storage before submitting the rest.

**Order of work**

1. Let the download and the shared scan finish.
2. Group works and editions. This runs locally from the catalogue and can start now.
3. Extract one task and check it. Then extract the rest.
4. Run discovery, fix the settings here, and run confirmation.

Code goes in `influence/`, private results in `exports/influence-<date>/` and aggregate tables in `data/influence_<date>/`. The plan
for keeping the volume files is in [HTRC_TRANSFER.md](../HTRC_TRANSFER.md).

## Decisions

Made by the author on 22 December 2026.

1. **Volumes.** Use all of them, shared with the authority study.
2. **Publication.** Named authors and titles may be published, with their counts. This is an exception to the project rule on book
   lists. Volume IDs, and lists of the books that name each author, stay private.
3. **Cut-offs.** Accepted as written: ten naming works, focus above 2, and ten *democracy* pages making up 5% of a book.
4. **Hand checks.** To be arranged, probably shared between the author and Claude. Report which of them checked each item.

## Changes made after freezing

1. **26 December 2026, before extracting any data: comparison pages added** to step 2, with the author's approval. The novelty study
   ([step 6](../notes/DIVERSITY_PLAN.md) of the diversity plan) needs ordinary pages from the same books, and saving them now avoids reading
   1.6 million files again. This study's questions, measures and tests are unchanged.
