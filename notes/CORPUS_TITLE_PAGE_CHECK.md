# Checking the 54 proposed date changes against HathiTrust

For Opus · Codex · 24 December 2026 · [Index review](CORPUS_INDEX_REVIEW.md) · [Dating rules](CORPUS_INDEX_PLAN.md#dates)

**Keep the label corrections for decade-level work, with flags for reprints and suspect labels.** Among 46 volumes with a usable
printed or issue date, the proposal gets the decade right in **39**, the catalogue in **4**. Both miss the scanned printing
decade for three reprints. The clearest bad changes are a century error in a dictionary (31) and a name followed by a date in
the label of a political economy textbook (32).

## What the comparison measures

I tried all 54 IDs in `exports/corpus-20261223/dates_to_check.csv`, preserving their row order. HathiTrust displayed scans for
52. Four bindings contain separately dated publications without a single date for the whole set (20, 28, 33, 47).
A passbook and a school circular lack a definite publication year (19, 44). Two volumes were search-only here (21, 51).
Those eight are unscored.

| Direction of proposed change | Sample | Scored | Catalogue year exact | Proposed year exact | Catalogue decade right | Proposed decade right |
|---|---:|---:|---:|---:|---:|---:|
| Earlier | 27 | 24 | 0 | 17 | 2 | 21 |
| Later | 27 | 22 | 2 | 15 | 2 | 18 |
| **Total** | **54** | **46** | **2** | **32** | **4** | **39** |

These are deliberately selected **changes of decade**, with 27 in each direction. They include related volumes of the same works.
The results cannot estimate accuracy across the index or among volumes whose dates stayed put.

I used the imprint of the scanned edition, accepting an explicit issue date or dated cover where appropriate. A collective
imprint dates the collection (54). For the almanacs the comparison is with the opening item (7). The score tests the date
even when the scanned title differs from the record (3, 53). I used the 2020 HathiTrust Extracted Features to locate likely
pages, then read the scans in the live reader and consulted its text layer for difficult type. The links use the reader's
scan numbers, which sometimes differ from the 2020 page sequences. The two search-only leads come solely from unordered
feature tokens and carry no score.

## Decisions for the index

- **Retain two dates for identifiable reprints.** For the history of the text, using the original issue years in 2, 37 and 43
  raises the proposed score to **42/46 by decade and 35/46 by year**. For the history of printed copies, keep 1963, 1985 and
  1985 respectively. An early issue date alone cannot establish when a particular page of a reprint was written.
- **Review the four changes that lose a correct catalogue decade.** In 4 and 5 the court terms precede publication.
  In 31 and 32 the catalogue has the exact year. Flag large jumps that contradict a closed imprint range and labels such
  as “Tilden 1895” before treating them as high confidence. Keep a reason and source for any manual override.
- **Store coverage separately where possible.** Rows 28 and 42 show why a school year can end after printing.
  Rows 20, 33 and 47 show why the last year in a binding can misdate earlier pages. For earliest-use claims check the
  individual issue containing the word.
- **Check language and identity independently.** The English sample includes Latin, French and German titles. Check the
  fraction of pages actually counted in each language before treating a volume with no hits as evidence of non-use.

## Evidence by volume

Each volume link opens the relevant scan, or the reader record where access was restricted. If the reader jumps elsewhere,
enter the linked number in its page sequence box. **Year** means an exact match, **Decade** means only the decade matches,
and **Miss** means a different decade. The observed column gives the date used in the first table.

### Proposed earlier

| No. | Volume and scan | Catalogue | Proposed | Observed | Proposal | Evidence |
|---:|---|---:|---:|---:|---|---|
| 1 | [Alabama reports II · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.35112102523125&seq=5) | 1840 | 1835 | 1836 | Decade | Porter’s January and June 1835 terms. Slade printed the volume in Tuskaloosa in 1836. |
| 2 | [Philosophical Transactions XXIV · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39076000296744&seq=7) | 1775 | 1705 | 1963 | Miss | The Royal Society volume covers 1704–05. Johnson and Kraus reprinted it in New York in 1963. |
| 3 | [Ritter and Preller · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433022670842&seq=7) | 1846 | 1838 | 1838 | Year | Hamburg, Perthes, 1838. The Latin *Historia philosophiae Graeco-Romanae* differs from the catalogue’s English Morrison translation. Year agrees, identity fails. |
| 4 | [Maryland appeals IX · 9](https://babel.hathitrust.org/cgi/pt?id=hvd.32044078564820&seq=9) | 1845 | 1838 | 1840 | Miss | Gill and Johnson cover 1837–38. John D. Toy printed the book in Baltimore in 1840. |
| 5 | [Pennsylvania reports IV · 11](https://babel.hathitrust.org/cgi/pt?id=hvd.32044078424199&seq=11) | 1828 | 1818 | 1821 | Miss | Abraham Small, Philadelphia, 1821. The enlarged imprint and [deposit notice](https://babel.hathitrust.org/cgi/pt?id=hvd.32044078424199&seq=12) agree. The label refers to 1818. |
| 6 | [Journals of Congress II · 11](https://babel.hathitrust.org/cgi/pt?id=mdp.35112203917747&seq=11) | 1789 | 1778 | 1778 | Year | Proceedings of 1776. Dunlap’s York-Town imprint reads MDCCLXXVIII. |
| 7 | [English almanacs · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433075876122&seq=7) | 1835 | 1799 | 1799 | Year | The opening *Gentleman’s Diary* gives 1799 in both the title and London imprint. This dates the opening item. |
| 8 | [History of the Works of the Learned I · 9](https://babel.hathitrust.org/cgi/pt?id=hvd.hxj9tu&seq=9) | 1743 | 1739 | 1739 | Year | London, Jacob Robinson, MDCCXXXIX. |
| 9 | [Maryland appeals VI · 9](https://babel.hathitrust.org/cgi/pt?id=mdp.35112102596725&seq=9) | 1845 | 1834 | 1836 | Decade | Cases from 1833–34. Baltimore imprint 1836. |
| 10 | [Archives de gynécologie · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015035960452&seq=7) | 1896 | 1879 | 1879 | Year | December 1879 issue, Paris imprint 1879. The title is French despite selection into the English sample. |
| 11 | [Tryon, Manual of Conchology III · 7](https://babel.hathitrust.org/cgi/pt?id=hvd.32044106213655&seq=7) | 1898 | 1881 | 1881 | Year | Philadelphia, published by the author, 1881. |
| 12 | [Dakota reports V · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.32044078653896&seq=5) | 1894 | 1889 | 1889 | Year | February 1888 to February 1889. West, St Paul, 1889. |
| 13 | [Dillon’s Reports II · 9](https://babel.hathitrust.org/cgi/pt?id=nyp.33433009471370&seq=9) | 1882 | 1873 | 1873 | Year | Davenport, Day, Egbert & Fidlar, 1873. Enlarged imprint agrees with the [copyright leaf](https://babel.hathitrust.org/cgi/pt?id=nyp.33433009471370&seq=10). |
| 14 | [Michigan Joint Documents · 5](https://babel.hathitrust.org/cgi/pt?id=msu.31293020492520&seq=5) | 1897 | 1858 | 1859 | Decade | The label says 1858. Hosmer & Kerr printed it in Lansing in 1859. |
| 15 | [Hertslet, Map of Europe III · 11](https://babel.hathitrust.org/cgi/pt?id=hvd.32044103157277&seq=11) | 1891 | 1875 | 1875 | Year | London, Butterworths and Harrison, 1875. |
| 16 | [Foss, Judges of England II · 9](https://babel.hathitrust.org/cgi/pt?id=mdp.35112101763722&seq=9) | 1864 | 1848 | 1848 | Year | London, Longman and partners, 1848. |
| 17 | [Foss, Judges of England I · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.35112101763854&seq=7) | 1864 | 1848 | 1848 | Year | London, Longman and partners, 1848. A second volume of the same work. |
| 18 | [Gray, Synoptical Flora II.1 · 7](https://babel.hathitrust.org/cgi/pt?id=ncs1.ark:/13960/t80k2gg91&seq=7) | 1884 | 1878 | 1878 | Year | New York, Ivison and partners, May 1878. |
| 19 | [Williamsburgh Savings Bank · 1](https://babel.hathitrust.org/cgi/pt?id=nnc2.ark:/13960/t0qr7d76j&seq=1) | 1925 | 1901 | — | Set or undated | Undated passbook cover. Dates on the [account leaf](https://babel.hathitrust.org/cgi/pt?id=nnc2.ark:/13960/t0qr7d76j&seq=4) concern transactions. Neither candidate is established as a printing year. |
| 20 | [Boston Public Library Bulletin · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015077749789&seq=7) | 1923 | 1915 | — | Set or undated | VII opens in March 1914. [VIII, no. 4](https://babel.hathitrust.org/cgi/pt?id=mdp.39015077749789&seq=775) is dated December 1915. The proposal dates the last issue. |
| 21 | [Cape of Good Hope reports VII](https://babel.hathitrust.org/cgi/pt?id=chi.67892151) | 1910 | 1890 | — | Blocked | Search only here. The 2020 features for scan 5 suggest 1901 alongside Juta. That lead needs visual confirmation. |
| 22 | [Railroad Reports XIII · 5](https://babel.hathitrust.org/cgi/pt?id=osu.32437121242529&seq=5) | 1913 | 1905 | 1905 | Year | Also numbered 36 in the American and English series. Michie, Charlottesville, 1905. |
| 23 | [Railroad Reports X · 9](https://babel.hathitrust.org/cgi/pt?id=coo.31924062171099&seq=9) | 1913 | 1904 | 1904 | Year | Michie, Charlottesville, 1904. |
| 24 | [Visitation of England and Wales II · 7](https://babel.hathitrust.org/cgi/pt?id=osu.32435067106807&seq=7) | 1921 | 1894 | 1894 | Year | Privately printed, 1894. |
| 25 | [North Carolina tax report · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.39015069254608&seq=5) | 1921 | 1911 | 1911 | Year | Raleigh, Edwards & Broughton, 1911. |
| 26 | [New York Times Current History IV · 5](https://babel.hathitrust.org/cgi/pt?id=nyp.33433081555041&seq=5) | 1920 | 1915 | 1915 | Year | New York Times Company, 1915. |
| 27 | [North Carolina tax report · 7](https://babel.hathitrust.org/cgi/pt?id=coo.31924066808498&seq=7) | 1921 | 1916 | 1917 | Decade | The title gives the reporting year 1916. The Raleigh imprint gives 1917. |

### Proposed later

| No. | Volume and scan | Catalogue | Proposed | Observed | Proposal | Evidence |
|---:|---|---:|---:|---:|---|---|
| 28 | [Hobart College catalogues · 343](https://babel.hathitrust.org/cgi/pt?id=uiug.30112111878614&seq=343) | 1845 | 1900 | — | Set or undated | The [first cover](https://babel.hathitrust.org/cgi/pt?id=uiug.30112111878614&seq=1) starts in 1895. The 1899–1900 catalogue has a Geneva imprint of MDCCCXCIX (1899). The end of the academic year crosses a decade. |
| 29 | [Geneva College register · 3](https://babel.hathitrust.org/cgi/pt?id=mdp.39015076425951&seq=3) | 1836 | 1841 | 1841 | Year | Academic year 1840–41. Stow and Frazee, Geneva, 1841. |
| 30 | [Bingham, New Cases V · 11](https://babel.hathitrust.org/cgi/pt?id=nyp.33433009491774&seq=11) | 1824 | 1839 | 1839 | Year | London, Saunders and Benning, 1839. The scan belongs to the *New Cases* series. |
| 31 | [General Dictionary X · 7](https://babel.hathitrust.org/cgi/pt?id=nyp.33433003139718&seq=7) | 1741 | 1841 | 1741 | Miss | London, Bettenham, MDCCXLI. The label’s 1841 is a century late. |
| 32 | [Cooper, Political Economy · 9](https://babel.hathitrust.org/cgi/pt?id=nyp.33433007989589&seq=9) | 1831 | 1895 | 1831 | Miss | Second edition, Columbia, South Carolina, 1831. The label “Tilden 1895” supplies no publication date for this edition. |
| 33 | [Massachusetts government registers · 17](https://babel.hathitrust.org/cgi/pt?id=hvd.hn4h3z&seq=17) | 1847 | 1864 | — | Set or undated | Boston title dated 1847 and [later register](https://babel.hathitrust.org/cgi/pt?id=hvd.hn4h3z&seq=491) dated 1864. The two candidate years describe different items in one binding. |
| 34 | [Union College catalogue · 3](https://babel.hathitrust.org/cgi/pt?id=mdp.39015076283012&seq=3) | 1835 | 1885 | 1885 | Year | Academic year 1884–85. Albany imprint 1885. |
| 35 | [Union University catalogue · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.39015076283053&seq=5) | 1835 | 1874 | 1874 | Year | Academic year 1873–74. Albany and Schenectady imprint 1874. |
| 36 | [Astronomical tables · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.39015077853060&seq=7) | 1720 | 1740 | 1740 | Year | The title identifies astronomical tables. Paris, Imprimerie Royale, MDCCXL. The catalogue title *Memoires* is generic. |
| 37 | [Neues Archiv XXXV · 7](https://babel.hathitrust.org/cgi/pt?id=uc1.aa0000602730&seq=7) | 1876 | 1910 | 1985 | Miss | Original issue 1910. Title and [verso](https://babel.hathitrust.org/cgi/pt?id=uc1.aa0000602730&seq=8) explicitly identify an unchanged 1985 reprint. |
| 38 | [North Dakota school laws · 5](https://babel.hathitrust.org/cgi/pt?id=hvd.32044030030464&seq=5) | 1896 | 1901 | 1901 | Year | Compiled June 1901. Bismarck, Tribune, 1901. |
| 39 | [Minnesota calendar · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.39015069381773&seq=5) | 1871 | 1886 | 1886 | Year | Academic year 1885–86. Minneapolis imprint 1886. |
| 40 | [Rolls Series 27, part 2 · 15](https://babel.hathitrust.org/cgi/pt?id=osu.32435026697961&seq=15) | 1858 | 1866 | 1866 | Year | *Royal and Other Historical Letters*, II. Longmans, London, 1866. |
| 41 | [Illinois statutes supplement · 5](https://babel.hathitrust.org/cgi/pt?id=umn.31951d02224868z&seq=5) | 1885 | 1892 | 1892 | Year | Chicago, Callaghan, 1892. The [preface](https://babel.hathitrust.org/cgi/pt?id=umn.31951d02224868z&seq=7) is dated February 1892. |
| 42 | [Indiana University Bulletin XVI.8 · 5](https://babel.hathitrust.org/cgi/pt?id=mdp.39015076487035&seq=5) | 1854 | 1919 | 1918 | Decade | The issue is dated 1 June 1918. The catalogue label extends to academic year 1918–19. |
| 43 | [Neues Archiv XXXI · 3](https://babel.hathitrust.org/cgi/pt?id=mdp.39015063403235&seq=3) | 1876 | 1906 | 1985 | Miss | Original issue 1906. Title explicitly identifies an unchanged 1985 reprint. |
| 44 | [Evanston Township High School · 1](https://babel.hathitrust.org/cgi/pt?id=mdp.39015074834923&seq=1) | 1892 | 1901 | — | Set or undated | The cover gives 1900–01. That establishes the school year and supports the 1900s, but does not establish which year it went to press. |
| 45 | [Balzac, Béatrix and The Purse · 11](https://babel.hathitrust.org/cgi/pt?id=nnc2.ark:/13960/t3gx9k43z&seq=11) | 1899 | 1900 | 1900 | Year | Philadelphia, Gebbie, 1900. |
| 46 | [Federal Statutes supplement II · 9](https://babel.hathitrust.org/cgi/pt?id=hvd.32044103137477&seq=9) | 1906 | 1912 | 1912 | Year | Edward Thompson, Northport, 1912. |
| 47 | [Porto Rico experiment station · 227](https://babel.hathitrust.org/cgi/pt?id=osu.32435023261803&seq=227) | 1906 | 1917 | — | Set or undated | The [1912 report](https://babel.hathitrust.org/cgi/pt?id=osu.32435023261803&seq=7) was issued in 1913. The 1917 report was issued on 20 September 1918. Several reports share this binding. |
| 48 | [Abbott’s Digest XVII · 7](https://babel.hathitrust.org/cgi/pt?id=iau.31858018806269&seq=7) | 1904 | 1912 | 1915 | Decade | Supplement IV runs to January 1913. Imprint and [copyright](https://babel.hathitrust.org/cgi/pt?id=iau.31858018806269&seq=8) give 1915. |
| 49 | [New Hampshire statutes supplement · 7](https://babel.hathitrust.org/cgi/pt?id=mdp.35112105219176&seq=7) | 1900 | 1913 | 1914 | Decade | Amendments through 1913. Concord imprint 1914. |
| 50 | [Federal Statutes supplement I · 7](https://babel.hathitrust.org/cgi/pt?id=hvd.32044103137469&seq=7) | 1906 | 1912 | 1912 | Year | Edward Thompson, Northport, 1912. |
| 51 | [Sobotta, Anatomy II](https://babel.hathitrust.org/cgi/pt?id=hvd.hc28mb) | 1907 | 1911 | — | Blocked | Search only here. The 2020 features for scan 8 include “Reprinted” and several years including 1911. They cannot establish the printing line. |
| 52 | [US judges, attorneys and marshals · 1](https://babel.hathitrust.org/cgi/pt?id=mdp.39015030793395&seq=1) | 1911 | 1921 | 1921 | Year | Dated 17 May 1921. Washington, Government Printing Office, 1921. |
| 53 | [Radio Operator, part I · 1](https://babel.hathitrust.org/cgi/pt?id=mdp.39015073461413&seq=1) | 1905 | 1925 | 1925 | Year | The cover gives *Radio Sets*, Washington, 1925. The catalogue names a 1905 visual signalling manual. |
| 54 | [Farmers’ Bulletins 1026–1050 · 5](https://babel.hathitrust.org/cgi/pt?id=osu.32435053119293&seq=5) | 1919 | 1920 | 1920 | Year | Collective title with contents and index, Washington, 1920. The [contents](https://babel.hathitrust.org/cgi/pt?id=osu.32435053119293&seq=7) list strawberry culture as the first component. |
