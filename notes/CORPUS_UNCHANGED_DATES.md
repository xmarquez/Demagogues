# How reliable are unchanged dates in the English index?

For Opus · Codex · 24 December 2026 · [Changed dates](CORPUS_TITLE_PAGE_CHECK.md) · [Dating rules](CORPUS_INDEX_PLAN.md#dates)

**For the default search, 29 of 30 checkable books were in the right decade and 28 had the right year.** All 27 checkable
high-confidence books matched exactly. There were 45 books in the draw, all from the main set. Nine were inaccessible
and six lacked a secure single year. One of those six has evidence against the catalogue year (51).

Across books and serials, **36/42 (86%) matched the year and 40/42 (95%) matched the decade**. These figures describe
the checkable volumes in an equally allocated sample. **There is too little evidence to give a reliability percentage
for the whole index.** The period from 1927 accounts for 69% of unchanged volumes. Only five of its 18 draws could
be checked, all government or agricultural publications. Only one draw predates 1800.

## What could be checked

| Unchanged year | Eligible volumes | Drawn | Limited view | Unresolved | Scored | Exact year | Right decade |
|---|---:|---:|---:|---:|---:|---:|---:|
| 1700–1849 | 285,269 | 18 | 0 | 2 | 16 | 14 | 15 |
| 1850–1899 | 997,396 | 18 | 0 | 1 | 17 | 13 | 16 |
| 1900–1926 | 1,383,524 | 18 | 6 | 8 | 4 | 4 | 4 |
| 1927–2019 | 6,015,040 | 18 | 13 | 0 | 5 | 5 | 5 |
| **Total** | 8,681,229 | 72 | 19 | 11 | 42 | 36 | 40 |

The first three periods match the [earlier check](CORPUS_TITLE_PAGE_CHECK.md). Here they give **31/37 exact and 35/37
by decade**. That earlier sample deliberately selected changes across decade boundaries. Comparing the two percentages
would mix up the effect of selecting difficult volumes with the effect of correcting dates.

## What to do with the discrepancies

- **For decade searches, keep the default and inspect pivotal hits.** Both decade misses are in the main set.
  [Massachusetts railroad reports](https://babel.hathitrust.org/cgi/pt?id=chi.47975053&seq=5) (4, high) cover 1849 but were printed in 1850.
  [Norfolk church heraldry II](https://babel.hathitrust.org/cgi/pt?id=yale.39002002213057&seq=7) (30, medium) was printed in 1889. The index year matches the end of
  the 1887–93 set and the volume label is empty. Flag hits like this when the imprint spans decades and no
  volume year identifies the part. The other book error, [Caines I](https://babel.hathitrust.org/cgi/pt?id=hvd.32044057882268&seq=5) (13, low), has an 1805 imprint
  and a catalogue year of 1807. The last year of cases, 1804, would also miss.
- **For serials, distinguish coverage from printing.** Of 27 drawn, 12 could be scored. Eight matched exactly and
  11 matched the decade. All four misses by year (4, 21, 27, 31) use the reporting or court year one year before
  printing. All four are high confidence. A year of coverage can be useful for dating the subject matter. For first
  appearances in print, check the imprint, especially at a decade boundary. A blanket one-year shift would spoil
  the eight exact matches.
- **Keep ranges visible.** Six volumes have multiple dates or a collective range (5, 16, 41, 44, 45, 48).
  In 16, 41 and 45, individual items cross decades. Assigning the last year to every page can move early evidence
  forward. In 44 the title corrects an impossible December 1921 to August 1921 label. The run ends in August 1922.
- **Treat the remaining five as uncertain.** Four titles lack a dated imprint (24, 40, 42, 47). Accepting the
  matching latest copyright years in 40, 42 and 47 would give 39/45 exact and 43/45 by decade. In 51 the
  [signed letter](https://babel.hathitrust.org/cgi/pt?id=osu.32435007861024&seq=13) rules out printing in 1914 without establishing a unique publication year.
  Counting that known conflict as a year error gives 36/43 on the stricter evidence.
- **For a follow-up, prioritise later books and repeating sets.** Seek copies of the same editions for the limited
  records, retaining the original draws. Sample repeating sets separately as none came up here. For German and
  French, repeat the split by book, serial and repeating set and report access by period before pooling results.

## Reproducing the draw and reading the evidence

I used the English `corpus-20261223/full/volumes.parquet` on Rāpoi. Eligible rows had `status = 'read'` and
`best_year = rights_year`. This excludes even changes within a decade. Both parts, all publication types and
all confidence levels were eligible. Within each period above, I took the 18 smallest DuckDB MD5 values of the
literal prefix `unchanged-20261224|` followed by the unmodified `htid`, in ascending hash order. Sampling was by
volume. The 72 IDs also have 72 distinct catalogue records. There were no replacements.

I used the 2020 Extracted Features to locate likely pages and checked the corresponding HathiTrust scans or their
reader text layer. I used the printed edition’s imprint, otherwise an explicit issue date, dated cover or dated
document heading. A year of coverage alone was insufficient. Row 28 uses the verso to resolve an OCR error in the date.
The score describes the dated item or collective title examined. It cannot establish the date of every page in a binding.

**Year** means an exact match. **Decade** means only the decade matched. **Miss** crosses a decade boundary.
**Unclear** means the scan left the year unresolved. **Limited** means HathiTrust offered limited view here.
Both unscored groups stay in the draw. The right-decade totals include exact matches. All books and unmarked serials
are in the main set. “Suppl.” identifies the supplement. The number after each title is the reader scan sequence.
If a link opens on another leaf, enter that number in the reader’s sequence box.

### 1700–1849

| No. | Volume and scan | Type · confidence | Index | Observed | Result | Evidence |
|---:|---|---|---:|---:|---|---|
| 1 | [Blair, Lectures II · 5](https://babel.hathitrust.org/cgi/pt?id=uc1.31822043028265&seq=5) | Book · high | 1783 | 1783 | Year | London, MDCCLXXXIII. |
| 2 | [Attic orators · 9](https://babel.hathitrust.org/cgi/pt?id=nyp.33433075914188&seq=9) | Book · high | 1828 | 1828 | Year | Dove, London, MDCCCXXVIII. The inner title is Demosthenes V. |
| 3 | [Bremner, Excursions I · 11](https://babel.hathitrust.org/cgi/pt?id=nyp.33433066624317&seq=11) | Book · high | 1840 | 1840 | Year | Colburn, London. |
| 4 | [Massachusetts railroad reports · 5](https://babel.hathitrust.org/cgi/pt?id=chi.47975053&seq=5) | Serial · high | 1849 | 1850 | **Miss** | The reports cover 1849. The Boston imprint is 1850. |
| 5 | [Martineau, Political Economy · 5](https://babel.hathitrust.org/cgi/pt?id=uc1.b0000191379&seq=5) | Book · medium | 1834 | — | Unclear | Part XI, London, 1832. [Part XV](https://babel.hathitrust.org/cgi/pt?id=uc1.b0000191379&seq=615) is dated 1833. No shared imprint established. |
| 6 | [Four Gospels I · 7](https://babel.hathitrust.org/cgi/pt?id=hvd.ah65eg&seq=7) | Book · high | 1841 | 1841 | Year | Boston and Providence. |
| 7 | [New York Senate report · 1](https://babel.hathitrust.org/cgi/pt?id=nnc2.ark:/13960/t0cv6xk2v&seq=1) | Book · high | 1845 | 1845 | Year | Opening heading dated 5 May 1845. |
| 8 | [Bacon, Fables of the Ancients · 11](https://babel.hathitrust.org/cgi/pt?id=nyp.33433068184369&seq=11) | Book · high | 1803 | 1803 | Year | London, Cundee. |
| 9 | [Lévizac, French grammar · 9](https://babel.hathitrust.org/cgi/pt?id=nyp.33433075916407&seq=9) | Book · high | 1820 | 1820 | Year | Collins, New York. |
| 10 | [Mental and Moral Philosophy · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.ah6sc3&seq=5) | Book · high | 1831 | 1831 | Year | MDCCCXXXI. |
| 11 | [Robert Ramble, Spain · 15](https://babel.hathitrust.org/cgi/pt?id=nyp.33433082548185&seq=15) | Book · high | 1839 | 1839 | Year | Pomeroy, Philadelphia. |
| 12 | [Parliamentary Debates XXXVIII · 7](https://babel.hathitrust.org/cgi/pt?id=njp.32101073432062&seq=7) | Suppl. serial · high | 1818 | 1818 | Year | London, Hansard. April–June debates. |
| 13 | [Caines, Cases I · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.32044057882268&seq=5) | Book · low | 1807 | 1805 | Decade | Hopkins and Seymour, New York. The index flagged an earlier label. |
| 14 | [Forrester, Portugal · 3](https://babel.hathitrust.org/cgi/pt?id=uc1.31175034882392&seq=3) | Book · high | 1845 | 1845 | Year | Menzies, Edinburgh. |
| 15 | [Montgomery, Omnipresence · 9](https://babel.hathitrust.org/cgi/pt?id=osu.32435015914260&seq=9) | Book · high | 1834 | 1834 | Year | Thirteenth edition, London, MDCCCXXXIV. |
| 16 | [Delaware and Hudson reports · 9](https://babel.hathitrust.org/cgi/pt?id=uiug.30112108188811&seq=9) | Suppl. serial · high | 1841 | — | Unclear | An 1832 title and a [separate 1841 title](https://babel.hathitrust.org/cgi/pt?id=uiug.30112108188811&seq=91). The unchanged year fits the latter. |
| 17 | [Colton, American Lakes II · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015067327018&seq=7) | Book · high | 1833 | 1833 | Year | Westley and Davis, London, MDCCCXXXIII. |
| 18 | [Hannah More, Works I · 9](https://babel.hathitrust.org/cgi/pt?id=mdp.39015024266291&seq=9) | Book · high | 1832 | 1832 | Year | Woodward, Philadelphia. |

### 1850–1899

| No. | Volume and scan | Type · confidence | Index | Observed | Result | Evidence |
|---:|---|---|---:|---:|---|---|
| 19 | [Carlyle, Past and Present · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.hn3hfj&seq=5) | Book · high | 1891 | 1891 | Year | Chapman and Hall, London. |
| 20 | [With the Cape Mounted Rifles · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433082456314&seq=7) | Book · high | 1881 | 1881 | Year | Bentley, London. |
| 21 | [Michigan agricultural transactions III · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433007598125&seq=7) | Serial · high | 1851 | 1852 | Decade | The 1851 transactions were printed in Lansing in 1852. |
| 22 | [Thomas Moore, Memoirs III · 11](https://babel.hathitrust.org/cgi/pt?id=hvd.32044012674180&seq=11) | Book · medium | 1853 | 1853 | Year | Little, Brown, Boston. |
| 23 | [British consular reports · 5](https://babel.hathitrust.org/cgi/pt?id=uiug.30112004466543&seq=5) | Suppl. serial · high | 1872 | 1872 | Year | Harrison and Sons, London, July 1872. |
| 24 | [Hours of Devotion · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.32044003416179&seq=5) | Book · high | 1868 | — | Unclear | Fifth edition, undated title. The [copyright leaf](https://babel.hathitrust.org/cgi/pt?id=hvd.32044003416179&seq=6) concerns registration and cannot date this edition. |
| 25 | [Howitt, Mabel on Midsummer Day · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433082357892&seq=7) | Book · high | 1881 | 1881 | Year | Osgood, Boston. |
| 26 | [Redgrave, Factory Acts · 5](https://babel.hathitrust.org/cgi/pt?id=uc1.$b240158&seq=5) | Book · high | 1895 | 1895 | Year | Shaw and Sons and Butterworth, London. |
| 27 | [Nova Scotia Historical Society IV · 5](https://babel.hathitrust.org/cgi/pt?id=uc1.$b714824&seq=5) | Suppl. serial · high | 1884 | 1885 | Decade | For 1884, printed in Halifax in 1885. |
| 28 | [Great Cats I Have Met · 13](https://babel.hathitrust.org/cgi/pt?id=loc.ark:/13960/t8tb1m53d&seq=13) | Book · high | 1896 | 1896 | Year | Alpha, Boston. The [verso](https://babel.hathitrust.org/cgi/pt?id=loc.ark:/13960/t8tb1m53d&seq=14) supports 1896 where the title OCR reads 1S96. |
| 29 | [Delaware’s Industries · 7](https://babel.hathitrust.org/cgi/pt?id=pst.000055524247&seq=7) | Book · high | 1891 | 1891 | Year | Philadelphia, based on the 1890 census. |
| 30 | [Farrer, Church Heraldry of Norfolk II · 7](https://babel.hathitrust.org/cgi/pt?id=yale.39002002213057&seq=7) | Book · medium | 1893 | 1889 | **Miss** | Goose, Norwich. The catalogue range ends in 1893. |
| 31 | [Illinois Supreme Court reports 121 · 7](https://babel.hathitrust.org/cgi/pt?id=coo.31924070263706&seq=7) | Serial · high | 1887 | 1888 | Decade | Cases through September 1887. Printed in Springfield in 1888. |
| 32 | [Legends of the St. Lawrence · 16](https://babel.hathitrust.org/cgi/pt?id=aeu.ark:/13960/t5q81qh45&seq=16) | Book · high | 1898 | 1898 | Year | Holiwell, Quebec, on the reproduced title. |
| 33 | [Bill Nye and Boomerang · 5](https://babel.hathitrust.org/cgi/pt?id=osu.32435017642851&seq=5) | Book · high | 1881 | 1881 | Year | Belford, Clarke, Chicago. |
| 34 | [Archer’s Register · 7](https://babel.hathitrust.org/cgi/pt?id=inu.30000117661433&seq=7) | Suppl. serial · high | 1895 | 1895 | Year | Cox, London. |
| 35 | [Memorial addresses for Rush Clark · 11](https://babel.hathitrust.org/cgi/pt?id=uva.x004788302&seq=11) | Book · high | 1881 | 1881 | Year | Government Printing Office, Washington. |
| 36 | [Ball, Star-land · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015030848025&seq=7) | Book · high | 1892 | 1892 | Year | Ginn, Boston. The [preface](https://babel.hathitrust.org/cgi/pt?id=mdp.39015030848025&seq=9) is dated 1889. |

### 1900–1926

| No. | Volume and scan | Type · confidence | Index | Observed | Result | Evidence |
|---:|---|---|---:|---:|---|---|
| 37 | [US Treasurer’s annual report](https://babel.hathitrust.org/cgi/pt?id=pst.000018418842) | Suppl. serial · high | 1904 | — | Limited | Limited view here. |
| 38 | [Loomis, A Sunset Idyl · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433066638317&seq=7) | Book · high | 1903 | 1903 | Year | Riverside Press, Cambridge. |
| 39 | [Anglo-American agreement on cataloging rules](https://babel.hathitrust.org/cgi/pt?id=hvd.hwxtbf) | Book · high | 1908 | — | Limited | Limited view here. |
| 40 | [Widdemer, A Minister of Grace · 7](https://babel.hathitrust.org/cgi/pt?id=chi.088150708&seq=7) | Book · high | 1922 | — | Unclear | Undated Burt edition by arrangement. [Harcourt copyright](https://babel.hathitrust.org/cgi/pt?id=chi.088150708&seq=8) 1922. |
| 41 | [North Dakota agricultural bulletins · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015066982508&seq=7) | Suppl. serial · high | 1911 | — | Unclear | June 1906 and [June 1910](https://babel.hathitrust.org/cgi/pt?id=mdp.39015066982508&seq=1183) in a 1906–11 run. |
| 42 | [Beveridge, The Bible as Good Reading · 7](https://babel.hathitrust.org/cgi/pt?id=hvd.ah56jx&seq=7) | Book · high | 1907 | — | Unclear | Undated Altemus title. [Copyright](https://babel.hathitrust.org/cgi/pt?id=hvd.ah56jx&seq=8) 1907. |
| 43 | [Public Health Reports 37, part 1 · 7](https://babel.hathitrust.org/cgi/pt?id=hvd.hx3bx9&seq=7) | Suppl. serial · high | 1922 | 1922 | Year | January–June. Government Printing Office, Washington. |
| 44 | [National Research Council Bulletin III · 7](https://babel.hathitrust.org/cgi/pt?id=njp.32101075691913&seq=7) | Serial · high | 1921 | — | Unclear | Collective imprint 1921–22. Label ends in August 1921, but the title says August 1922. Same decade either way. |
| 45 | [Massachusetts employment reports · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015064404927&seq=7) | Suppl. serial · high | 1922 | — | Unclear | 1907 report printed 1908, [1921 report](https://babel.hathitrust.org/cgi/pt?id=mdp.39015064404927&seq=519) with [1922 running date](https://babel.hathitrust.org/cgi/pt?id=mdp.39015064404927&seq=533). |
| 46 | [The Looking Glass](https://babel.hathitrust.org/cgi/pt?id=umn.31951001793651i) | Book · high | 1917 | — | Limited | Limited view here. |
| 47 | [Thompson, How to Make Show Cards · 7](https://babel.hathitrust.org/cgi/pt?id=uc1.$b243248&seq=7) | Book · high | 1916 | — | Unclear | Undated second edition. [Copyright](https://babel.hathitrust.org/cgi/pt?id=uc1.$b243248&seq=8) 1911 and 1916. |
| 48 | [Wisconsin conference yearbooks · 15](https://babel.hathitrust.org/cgi/pt?id=wu.89067566687&seq=15) | Serial · high | 1918 | — | Unclear | 1914 title and [1918 running head](https://babel.hathitrust.org/cgi/pt?id=wu.89067566687&seq=1048). Multiple years in one decade. |
| 49 | [Proceedings, 1911–12](https://babel.hathitrust.org/cgi/pt?id=nyp.33433082139027) | Suppl. serial · high | 1912 | — | Limited | Limited view here. |
| 50 | [American Chemical Journal XXX · 7](https://babel.hathitrust.org/cgi/pt?id=umn.31951000617551t&seq=7) | Suppl. serial · high | 1903 | 1903 | Year | July–December 1903, Baltimore. |
| 51 | [Bruère, Office of Chamberlain · 5](https://babel.hathitrust.org/cgi/pt?id=osu.32435007861024&seq=5) | Book · high | 1914 | — | Unclear | 1914 on the title, undated [printer’s line](https://babel.hathitrust.org/cgi/pt?id=osu.32435007861024&seq=6). Bruère [signed the letter](https://babel.hathitrust.org/cgi/pt?id=osu.32435007861024&seq=13) on 1 May 1915. The copy must be later than 1914. |
| 52 | [Deeds of Arrangement](https://babel.hathitrust.org/cgi/pt?id=uiug.30112087230261) | Book · high | 1907 | — | Limited | Limited view here. |
| 53 | [International Studio XXIII · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.39015086590745&seq=5) | Serial · high | 1904 | 1904 | Year | John Lane, New York, MCMIV. |
| 54 | [Contemporary British Philosophy II](https://babel.hathitrust.org/cgi/pt?id=uiug.30112117998952) | Book · high | 1925 | — | Limited | Limited view here. |

### 1927–2019

| No. | Volume and scan | Type · confidence | Index | Observed | Result | Evidence |
|---:|---|---|---:|---:|---|---|
| 55 | [Tokyo technology faculty memoirs](https://babel.hathitrust.org/cgi/pt?id=coo.31924004374934) | Suppl. serial · high | 1958 | — | Limited | Limited view here. |
| 56 | [Nelson’s investment managers directory II](https://babel.hathitrust.org/cgi/pt?id=inu.30000121894244) | Serial · high | 2005 | — | Limited | Limited view here. |
| 57 | [Indian Tobacco](https://babel.hathitrust.org/cgi/pt?id=coo.31924066963624) | Suppl. serial · high | 1958 | — | Limited | Limited view here. |
| 58 | [GAO Review · 1](https://babel.hathitrust.org/cgi/pt?id=uiug.30112106586008&seq=1) | Suppl. serial · low | 1974 | 1974 | Year | Winter 1974 cover. |
| 59 | [Oriens Antiquus XIX](https://babel.hathitrust.org/cgi/pt?id=inu.30000123026068) | Suppl. serial · high | 1980 | — | Limited | Limited view here. |
| 60 | [Intersection sight distance · 4](https://babel.hathitrust.org/cgi/pt?id=ien.35556020457495&seq=4) | Book · high | 1986 | 1986 | Year | FHWA report and [report data sheet](https://babel.hathitrust.org/cgi/pt?id=ien.35556020457495&seq=6) say September 1986, despite 87 in the number. |
| 61 | [Caduceus](https://babel.hathitrust.org/cgi/pt?id=mdp.39015068303687) | Suppl. serial · high | 1943 | — | Limited | Limited view here. |
| 62 | [Indiana financial report II](https://babel.hathitrust.org/cgi/pt?id=inu.30000048886364) | Serial · high | 1997 | — | Limited | Limited view here. |
| 63 | [Oklahoma experiment station 161 · 5](https://babel.hathitrust.org/cgi/pt?id=uiug.30112019803748&seq=5) | Book · high | 1927 | 1927 | Year | January 1927 issue reporting experiments in 1924–26. |
| 64 | [Love, Anarchy, and Emma Goldman](https://babel.hathitrust.org/cgi/pt?id=mdp.39015008724646) | Book · high | 1984 | — | Limited | Limited view here. |
| 65 | [More Production Through Training · 3](https://babel.hathitrust.org/cgi/pt?id=mdp.39015075019227&seq=3) | Book · high | 1942 | 1942 | Year | Training Within Industry, January 1942. |
| 66 | [Flax Production in Texas](https://babel.hathitrust.org/cgi/pt?id=uiug.30112019879698) | Book · high | 1960 | — | Limited | Limited view here. |
| 67 | [Library Architecture, 1800–1875](https://babel.hathitrust.org/cgi/pt?id=mdp.39015030343092) | Book · high | 1961 | — | Limited | Limited view here. |
| 68 | [JAG Journal · 7](https://babel.hathitrust.org/cgi/pt?id=osu.32437010981112&seq=7) | Suppl. serial · high | 1953 | 1953 | Year | January 1953 issue. |
| 69 | [Law Quadrangle Notes](https://babel.hathitrust.org/cgi/pt?id=mdp.35112103658482) | Serial · high | 1982 | — | Limited | Limited view here. |
| 70 | [Electronic Properties of Two-Dimensional Systems](https://babel.hathitrust.org/cgi/pt?id=osu.32435005178686) | Book · high | 1978 | — | Limited | Limited view here. |
| 71 | [The Trouble with Harry Hay](https://babel.hathitrust.org/cgi/pt?id=uva.x001859454) | Book · high | 1990 | — | Limited | Limited view here. |
| 72 | [New Engineer](https://babel.hathitrust.org/cgi/pt?id=mdp.39015029593863) | Suppl. serial · high | 1976 | — | Limited | Limited view here. |
