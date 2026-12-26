"""Build the hand-check workbook from the tables made by sample.py. Usage: py marxism/sheets.py POOL PRIVATE OUT

Claude's first pass is written here, by row of the sampled tables, so it can be traced. It rests on catalogue titles and
general knowledge. Nobody has opened the books.
"""
import csv
import gzip
import re
import sys
from collections import defaultdict
from pathlib import Path

from openpyxl import Workbook
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter as col
from openpyxl.worksheet.datavalidation import DataValidation

BY = {63: ("Wrong", "Court record. Zinoviev is the defendant, not the author."),
      40: ("Unsure", "Khrushchev's words, but picked and analysed by someone else."),
      52: ("Unsure", "Trial records. Rákosi speaks in them, but isn't the only voice."),
      79: ("Unsure", "Historical documents edited by Hobsbawm, so mostly other people's words."),
      35: ("Correct", "Edited by Hill. He is likely to be one of the three essayists."),
      71: ("Correct", "Interviews with Castro."),
      98: ("Correct", "Written with Vo Nguyen Giap, who is also on the list.")}
ABOUT = {5: ("Wrong", "A life of Stalin. Only the publishing institute is named after Marx."),
         71: ("Wrong", "About the Marx Brothers. The rule missed the small b in 'brothers'."),
         61: ("Wrong", "The same book as Pérez Díaz 1978, catalogued twice under two spellings of the name."),
         16: ("Unsure", "A party statement by Marxists, not a book about Marxism."),
         43: ("Unsure", "A party report. 'Marxist' is part of the party's name."),
         22: ("Unsure", "General intellectual history. Marx marks the starting point."),
         39: ("Unsure", "The title is Indonesian, and Marxism is one of several topics."),
         62: ("Unsure", "Mainly about the United States."),
         67: ("Unsure", "About career education, using Marx as one of three thinkers."),
         88: ("Unsure", "About Communist countries' economies more than Marxism."),
         90: ("Unsure", "Marxism is one of three ideologies compared.")}
AUTHORS = {"Garaudy, Roger": "Right person, but his views changed a great deal after about 1970, and one title here is from that later period. Move him to the doubtful list?",
           "Litvinov, Maksim": "Right person, but 'Notes for a journal' is widely thought to be a forgery. Drop that title?",
           "Kun, Bela": "Right person. He led the short Hungarian Soviet government of 1919. Mark as a ruler?",
           "Guevara, Che": "Right person. He was a minister in Cuba. Mark as a ruler?",
           "Trotsky, Leon": "Right person. He held high Soviet office until 1925, but is not marked as a ruler. Keep it that way? The same goes for Bukharin, Zinoviev, Radek and Lunacharsky.",
           "Olgin, Moissaye": "Right person, but he wrote much of his work in Yiddish. Still count as an English-language writer?",
           "Marcuse, Herbert": "Right person, but some titles are translated from German. Still count as an English-language writer?"}
OUT, ASK = "Leave out", "Unsure"
GENERAL = {"dadoo|1909": (OUT, "Leader of the South African Communist Party."), "josh|1898": (OUT, "Indian Communist leader."),
           "spirkin|1918": (OUT, "Soviet philosopher. The book is on Lenin."), "patolichev|1908": (OUT, "Soviet minister and party official."),
           "petras|1937": (OUT, "Marxist sociologist."), "szymanski|1941": (OUT, "Marxist sociologist."), "kemp|1921": (OUT, "British Trotskyist historian."),
           "reisner|1895": (OUT, "Bolshevik writer."), "barker|1939": (OUT, "British Marxist, if this is the Socialist Workers Party writer."),
           "blech|1894": (OUT, "Wrote on Marxian economics as William J. Blake."), "ridley|1897": (OUT, "British Marxist writer."),
           "ramsay|1949": (ASK, "Wrote with Marxist sociologists."), "moss|1918": (ASK, "Historian of the Australian Communist Party, probably a member."),
           "mukherjee|1933": (ASK, "Possibly an Indian Communist writer."), "wheeler|1908": (ASK, "Economist who moved to Communist Czechoslovakia."),
           "zeitlin|1935": (ASK, "Sociologist influenced by Marx."), "feenberg|1943": (ASK, "Philosopher in the tradition of Lukács and Marcuse."),
           "needham|1900": (ASK, "Historian of science sympathetic to Marxism."), "gorky|1868": (ASK, "Close to the Bolsheviks, but mainly a novelist."),
           "rodzinski|1918": (ASK, "Historian and diplomat from Communist Poland."), "mugabe|1924": (ASK, "Called himself a Marxist-Leninist at the time."),
           "mckay|1890": (ASK, "Linked to Communism in the 1920s. Mainly a poet and novelist."), "robeson|1898": (ASK, "Close to the Communist Party. Mainly a performer."),
           "lane|1851": (ASK, "Anti-state communist, closer to anarchism."), "de la torre|1943": (ASK, "Theologian on the Philippine left."),
           "kevans|1939": (ASK, "Left-wing Australian poet, possibly a Communist."), "burnham|1923": (ASK, "Leader of Guyana who called his programme socialist."),
           "gleeck|1912": (ASK, "Same person as 'Gleek'. Used twice in one period, so drop one."), "gleek|1912": (ASK, "Same person as 'Gleeck'."),
           "ghose|1921": (ASK, "Probably the same person as 'Ghosha'. If so, drop one."), "ghosha|1921": (ASK, "Probably the same person as 'Ghose'.")}
ANON = {"The theory of the proletarian revolution": "No author. Probably an official Marxist text.",
        "Leninism and the world revolutionary working-class movement": "No author. Probably an official Marxist text."}
DIFFERENT = {("De Leon, Daniel", "de leon"), ("Liu Shaoqi", "joint statement of chairman liu shao"), ("Zhou Enlai", "report on the work of the government"),
             ("Mao Zedong", "mao tse"), ("Brezhnev, Leonid", "peace"), ("Guevara, Che", "che"), ("Draper, Hal", "marx"), ("Davis, Angela", "women")}

FONT, INK = "Arial", "1F2937"
HEAD, INPUT = PatternFill("solid", fgColor="E5E7EB"), PatternFill("solid", fgColor="FFFF99")
LOOK = {"Wrong": "F8D7DA", "Leave out": "F8D7DA", "Same work": "F8D7DA", "Unsure": "FCE8C5"}
LINE = Border(bottom=Side(style="thin", color="D1D5DB"))
RANK = {"Wrong": 0, "Leave out": 0, "Same work": 0, "Unsure": 1}


def rows(path):
    with open(path, encoding="utf8") as f:
        return list(csv.DictReader(f, delimiter="\t"))


def sheet(wb, name, ask, head, widths, data, options, link=None):
    """data rows end with Claude's pass and reason. Adds the reader's decision, note and the result."""
    ws = wb.create_sheet(name)
    ws["A1"], ws["A1"].font = ask, Font(name=FONT, size=11, bold=True, color=INK)
    head = head + ["Claude's first pass", "Claude's reason", "Your decision", "Your note", "Result"]
    widths = widths + [15, 44, 15, 30, 13]
    n = len(head)
    p, d = col(n - 4), col(n - 2)
    for j, (h, w) in enumerate(zip(head, widths), 1):
        c = ws.cell(3, j, h)
        c.font, c.fill, c.alignment = Font(name=FONT, size=10, bold=True, color=INK), HEAD, Alignment(wrap_text=True, vertical="center")
        ws.column_dimensions[col(j)].width = w
    for i, r in enumerate(data, 4):
        for j, v in enumerate(list(r) + [None, None, f'=IF(OR({d}{i}="",{d}{i}="Agree"),{p}{i},{d}{i})'], 1):
            c = ws.cell(i, j, v)
            c.font, c.border, c.alignment = Font(name=FONT, size=10, color=INK), LINE, Alignment(wrap_text=True, vertical="top")
        tall = max(sum(len(x) * 1.15 // w + 1 for x in str(v).split("\n")) for v, w in zip(r, widths) if v is not None)
        ws.row_dimensions[i].height = 13.5 * tall + 3
        if r[-2] in LOOK:
            ws.cell(i, n - 4).fill = PatternFill("solid", fgColor=LOOK[r[-2]])
        ws.cell(i, n - 2).fill = ws.cell(i, n - 1).fill = INPUT
        if link and r[link - 1]:
            c = ws.cell(i, link)
            c.hyperlink = "https://hdl.handle.net/2027/" + r[link - 1]
            c.font = Font(name=FONT, size=10, color="1D4ED8", underline="single")
    last = len(data) + 3
    v = DataValidation(type="list", formula1='"' + ",".join(["Agree"] + options) + '"', allow_blank=True)
    v.error, v.errorTitle = "Please pick one of the listed options.", "Not an option"
    v.add(f"{d}4:{d}{last}")
    ws.add_data_validation(v)
    ws.freeze_panes, ws.auto_filter.ref = "B4", f"A3:{col(n)}{last}"
    ws.page_setup.orientation, ws.page_setup.fitToWidth, ws.page_setup.fitToHeight = "landscape", 1, 0
    ws.sheet_properties.pageSetUpPr.fitToPage = True
    ws.print_title_rows = "3:3"
    return f"'{name}'!${d}$4:${d}${last}", f"'{name}'!${col(n)}$4:${col(n)}${last}", len(data)


def main(pool, private, out):
    if Path(out).exists():
        sys.exit(f"{out} already exists and may hold your answers. Move it or choose another name.")
    private = Path(private)
    checks = private / "checks"
    order = lambda data: sorted(data, key=lambda r: RANK.get(r[-2], 2))  # noqa: E731
    wb = Workbook()
    top = wb.active
    top.title = "Start here"

    a = [(r["author"], "First 59" if r["list"] == "first" else "Added", "Yes" if r["ruler"] == "1" else "", "Yes" if r["english"] == "1" else "",
          re.sub(r" \| ", "\n", r["headings"]), int(r["works"]), re.sub(r" \| ", "\n", r["examples"]),
          "No books" if r["volumes"] == "0" else "Unsure" if r["author"] in AUTHORS else "Correct",
          "No book with a democracy page, so no effect." if r["volumes"] == "0" else AUTHORS.get(r["author"], "")) for r in rows(checks / "authors.tsv")]
    assert set(AUTHORS) <= {r[0] for r in a}
    s1 = sheet(wb, "1 Authors", "Are these headings the right person, and are the ruler and English marks right?",
               ["Author", "List", "Ruler", "Writes in English", "Catalogue headings (volumes)", "Works", "Example titles"],
               [24, 10, 8, 10, 42, 8, 52], order(a), ["Correct", "Wrong", "Unsure"])

    def titles(name, first):
        x = [(r["listed_as"] if name == "by" else r["heading"] or "(none)", r["period"], int(r["year"]), r["title"], r["htid"]) + first.get(i, ("Correct", ""))
             for i, r in enumerate(rows(checks / (name + ".tsv")), 1)]
        assert len(x) == 100
        return order(x)
    head, w = ["Author", "Period", "Printed", "Title", "HathiTrust ID"], [28, 12, 9, 70, 26]
    s2 = sheet(wb, "2 By Marxists", "Is this book mainly the listed author's own writing, speeches or interviews?", head, w, titles("by", BY),
               ["Correct", "Wrong", "Unsure"], 5)
    s3 = sheet(wb, "3 About Marxism", "Is Marx or Marxism a main subject, or does the book say it takes a Marxist view?", head, w, titles("about", ABOUT),
               ["Correct", "Wrong", "Unsure"], 5)

    chosen = list(csv.DictReader(open(private / "matches.csv", encoding="utf8")))
    people = defaultdict(list)
    for r in chosen:
        k = r["match_author"].split("|")
        people[k[0] + "|" + k[-1] if len(k) == 3 else r["match_title"]].append(r)
    g = []
    for k, (verdict, why) in {**GENERAL, **{t: (OUT, w) for t, w in ANON.items()}}.items():
        hit = people.get(k) or next((v for t, v in people.items() if k in ANON and t.startswith(k)), None)
        assert hit, k
        g.append((hit[0]["match_heading"] or "(none)", ", ".join(sorted({r["period"] for r in hit})),
                  ", ".join(sorted({"About Marxism" if r["group"] == "about" else "Placebo" if r["set"] == "placebo" else "Main" for r in hit})), len(hit),
                  "\n".join(sorted({r["match_title"][:90] for r in hit})[:4]), verdict, why))
    s4 = sheet(wb, "4 General authors", "Should this author be left out of the general side?", ["Author", "Period", "Matched to", "Books", "Titles"],
               [32, 14, 16, 8, 62], order(g), ["Leave out", "Keep", "Unsure"])

    mine = [r for r in chosen if r["group"] == "by" and r["set"] == "match"]
    ids = {r["htid"] for r in mine}
    with gzip.open(pool, "rt", encoding="utf8", errors="replace") as f:
        book = {r["htid"]: r for r in csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE) if r["htid"] in ids}
    pairs = defaultdict(list)
    for r in mine:
        t = re.sub(r"^(the|an?) ", "", re.split(r"[^\w' ]", book[r["htid"]]["title"].lower())[0].strip())
        pairs[r["period"], r["author"], t].append(book[r["htid"]])
    dup = []
    for (p, author, t), v in pairs.items():
        if len(v) > 1:
            other = (author, t) in DIFFERENT
            dup.append((author, p, len(v), "\n".join(f"{b['year']}: {b['title'][:120]}" for b in sorted(v, key=lambda b: b["year"])),
                        "Different" if other else "Same work", "" if other else "Same title. Editions may differ. Keep one."))
    s5 = sheet(wb, "5 Same work twice", "Are these the same work, so that only one should stay?", ["Author", "Period", "Books", "Titles"], [24, 12, 8, 86],
               order(dup), ["Same work", "Different", "Unsure"])

    ws = wb.create_sheet("All general authors")
    ws["A1"], ws["A1"].font = "For reference: every author on the general side. Nothing to fill in.", Font(name=FONT, size=11, bold=True, color=INK)
    for j, (h, x) in enumerate((("Author", 44), ("Periods", 26), ("Books", 8), ("Example title", 90)), 1):
        c = ws.cell(3, j, h)
        c.font, c.fill = Font(name=FONT, size=10, bold=True, color=INK), HEAD
        ws.column_dimensions[col(j)].width = x
    listed = rows(checks / "general.tsv")
    for i, r in enumerate(listed, 4):
        for j, v in enumerate((r["heading"], r["periods"], int(r["books"]), r["example"]), 1):
            ws.cell(i, j, v).font = Font(name=FONT, size=10, color=INK)
    ws.freeze_panes, ws.auto_filter.ref = "B4", f"A3:D{len(listed) + 3}"

    def put(cell, v, bold=False, size=10):
        top[cell] = v
        top[cell].font, top[cell].alignment = Font(name=FONT, size=size, bold=bold, color=INK), Alignment(wrap_text=True, vertical="top")
    put("A1", "Hand checks: democracy in Marxist books", True, 14)
    top.merge_cells("A1:F1")
    top.row_dimensions[1].height = 24
    top.page_setup.orientation, top.page_setup.fitToWidth, top.page_setup.fitToHeight = "landscape", 1, 0
    top.sheet_properties.pageSetUpPr.fitToPage = True
    lines = ["Fill in the yellow cells only. In 'Your decision', pick Agree to accept Claude's first pass, or pick a different answer.",
             "Rows Claude marked as wrong, to leave out, the same work or unsure come first on each sheet. Leave a row blank if you haven't checked it.",
             "Claude's pass uses catalogue titles and general knowledge. No books were opened, and Claude can be wrong about who someone was.",
             "HathiTrust IDs link to the book's page."]
    for i, t in enumerate(lines, 2):
        top.merge_cells(f"A{i}:F{i}")
        put(f"A{i}", t)
        top.row_dimensions[i].height = 28
    put("A7", "Example", True)
    for j, (h, v) in enumerate((("Claude's first pass", "Unsure"), ("Your decision", "Correct"), ("Your note", "I know this edition. The essays are all his."), ("Result", "Correct")), 1):
        put(f"{col(j)}8", h, True)
        top[f"{col(j)}8"].fill = HEAD
        put(f"{col(j)}9", v)
    top["B9"].fill = top["C9"].fill = INPUT
    put("A11", "Progress", True)
    for j, h in enumerate(("Sheet", "Rows", "Checked by you", "Correct so far", "Needed", "Result so far"), 1):
        put(f"{col(j)}12", h, True)
        top[f"{col(j)}12"].fill = HEAD
    need = {"1 Authors": None, "2 By Marxists": 95, "3 About Marxism": 90}
    for i, (name, s) in enumerate((("1 Authors", s1), ("2 By Marxists", s2), ("3 About Marxism", s3), ("4 General authors", s4), ("5 Same work twice", s5)), 13):
        put(f"A{i}", name)
        put(f"B{i}", s[2])
        put(f"C{i}", f"=COUNTA({s[0]})")
        if name in need:
            put(f"D{i}", f'=COUNTIF({s[1]},"Correct")')
        if need.get(name):
            put(f"E{i}", need[name])
            put(f"F{i}", f'=IF(D{i}>=E{i},"Meets the target",IF(D{i}+COUNTIF({s[1]},"Unsure")>=E{i},"Depends on the unsure rows","Below the target"))'
                          f'&IF(C{i}<B{i}," ("&(B{i}-C{i})&" rows not checked by you)","")')
    put("A19", "'Correct so far' uses Claude's answer for any row you haven't checked. The targets (95 and 90 of 100) come from marxism/protocol.md. The 15 authors with no books don't count as correct or wrong.")
    top.merge_cells("A19:F19")
    top.row_dimensions[19].height = 28
    for c, x in zip("ABCDEF", (24, 16, 34, 18, 12, 54)):
        top.column_dimensions[c].width = x
    wb.save(out)


if __name__ == "__main__":
    main(*sys.argv[1:])
