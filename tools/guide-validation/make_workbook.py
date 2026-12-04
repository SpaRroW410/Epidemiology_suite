"""Build docs/guide_validation/guide_validation.xlsx from the battery's CSV files (run tools/guide-validation/run.R first).

    python3 tools/guide-validation/make_workbook.py

Sheets: Read me, Summary (hit rates as formulas over the Articles sheet), Articles (one row per article: the owner's entry, the
PubMed record, where the guide went from the title and from the title with the abstract, the verdicts), Expected routes, Gaps.
"""
import csv
import re
from pathlib import Path

from openpyxl import Workbook
from openpyxl.comments import Comment
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter
from openpyxl.worksheet.datavalidation import DataValidation

HERE = Path("tools/guide-validation")
OUT = Path("docs/guide_validation/guide_validation.xlsx")

FONT = "Arial"
HEAD_FILL = PatternFill("solid", fgColor="0E5A6A")          # the app's teal
HEAD_FONT = Font(name=FONT, bold=True, color="FFFFFF")
INPUT_FONT = Font(name=FONT, color="0000FF")                  # the owner's entries
BODY_FONT = Font(name=FONT)
BOLD = Font(name=FONT, bold=True)
TITLE_FONT = Font(name=FONT, bold=True, size=14, color="0E5A6A")
THIN = Side(style="thin", color="A9CDD5")
BORDER = Border(left=THIN, right=THIN, top=THIN, bottom=THIN)
WRAP = Alignment(wrap_text=True, vertical="top")
VERDICT_FILL = {
    "Right end point": "C6EFCE", "Right route, then asks": "C6EFCE", "Right: not a study": "C6EFCE",
    "Right start, then asks": "FFEB9C", "Offers designs, incl. the right one": "FFEB9C", "Wrong route": "FFC7CE", "No route": "FFC7CE", "No expected route defined": "D9D9D9",
}
RIGHT = ["Right end point", "Right route, then asks", "Right start, then asks", "Right: not a study", "Offers designs, incl. the right one"]


def read(name):
    with open(HERE / name, encoding="utf-8") as f:
        return list(csv.DictReader(f))


articles = read("articles.csv")
results = {r["id"]: r for r in read("results.csv")}
routes = read("expected_routes.csv")
gaps = read("gaps.csv")


def pubmed_check(a, r):
    """Differences between the owner's entry and the PubMed record (not judged: listed for a look)."""
    notes = []
    if not r["pmid"]:
        notes.append("Not found in PubMed by this DOI: the title alone was used" if a["doi_pmid"].strip() else
                     "No DOI or PMID given and not found by a PubMed title search: the title alone was used")
        return "; ".join(notes)
    if r["pubmed_year"] and a["year"] and r["pubmed_year"] != a["year"].strip():
        notes.append(f"PubMed year {r['pubmed_year']} (entered {a['year']})")
    first_owner = re.split(r"[ ;,]", a["authors"].strip())[0].lower()
    first_pubmed = re.split(r"[ ;,]", r["pubmed_authors"].strip())[0].lower() if r["pubmed_authors"] else ""
    if first_pubmed and first_owner and first_owner != first_pubmed:
        notes.append(f"PubMed first author {r['pubmed_authors'].split(';')[0]}")
    if r["pubmed_authors"] and a["authors"].strip():
        owner_names = {re.split(r"\s", x.strip())[0].lower() for x in a["authors"].split(";") if x.strip() and "et al" not in x}
        pubmed_names = {re.split(r"\s", x.strip())[0].lower() for x in r["pubmed_authors"].split(";") if x.strip()}
        missing = sorted(owner_names - pubmed_names)
        if missing:
            notes.append("Authors not in the PubMed record: " + ", ".join(m.title() for m in missing))
    types = r["publication_types"]
    st = a["study_type"].lower()
    if "Randomized Controlled Trial" in types and "random" not in st:
        notes.append("PubMed tags it a Randomized Controlled Trial")
    if "Clinical Trial Protocol" in types and "trial" not in st and "protocol" not in st:
        notes.append("PubMed type: Clinical Trial Protocol")
    if r["has_abstract"] != "TRUE":
        notes.append("No abstract in PubMed")
    return "; ".join(notes) if notes else "Matches"


wb = Workbook()

# --- Articles --------------------------------------------------------------------------------------------------------------
ws = wb.active
ws.title = "Articles"
cols = [
    ("#", 5), ("Batch", 14), ("Title", 60), ("Authors", 30), ("Year", 7), ("Journal", 18), ("DOI / PMID", 24), ("Study type (as reported)", 24),
    ("PMID", 11), ("PubMed publication types", 30), ("PubMed check", 40), ("Expected route", 44), ("Calculator for this design?", 40),
    ("Title only: verdict", 20), ("Title only: where the guide went", 60), ("Title only: stopped at", 50), ("Title only: calculator", 40),
    ("Title + abstract: verdict", 20), ("Title + abstract: where the guide went", 60), ("Title + abstract: stopped at", 50),
    ("Title + abstract: calculator", 40), ("Notes", 40),
]
for j, (name, width) in enumerate(cols, 1):
    c = ws.cell(row=1, column=j, value=name)
    c.font, c.fill, c.alignment, c.border = HEAD_FONT, HEAD_FILL, Alignment(wrap_text=True, vertical="center"), BORDER
    ws.column_dimensions[get_column_letter(j)].width = width
ws.row_dimensions[1].height = 32
ws.freeze_panes = "D2"

def article_ids(text):
    """'22, 27, 54-66' -> ['22', '27', '54', ..., '66']"""
    out = []
    for part in filter(None, (p.strip() for p in text.split(","))):
        lo, _, hi = part.partition("-")
        out += [str(k) for k in range(int(lo), int(hi) + 1)] if hi else [lo]
    return out


notes_by_id = {}
for g in gaps:
    if g.get("article_id") and g.get("note"):
        note = g["note"] + (" (fixed: see Gaps)" if g.get("status", "").startswith("Fixed") else "")
        for aid in article_ids(g["article_id"]):
            notes_by_id[aid] = "; ".join(filter(None, [notes_by_id.get(aid), note]))
for i, a in enumerate(articles, 2):
    r = results[a["id"]]
    stop1 = f"{r['title_stop']}: {r['title_where']}" if r["title_stop"] != "no route found" else "no route found"
    stop2 = f"{r['abs_stop']}: {r['abs_where']}" if r["abs_stop"] != "no route found" else "no route found"
    row = [int(a["id"]), a["batch"], a["title"], a["authors"], a["year"], a["journal"], a["doi_pmid"], a["study_type"],
           r["pmid"] or "-", r["publication_types"] or "-", pubmed_check(a, r), r["expected_route"], r["calculator_exists"],
           r["title_verdict"], r["title_path"] or "-", stop1, r["title_calculator"] or "-",
           r["abs_verdict"] if r["has_abstract"] == "TRUE" else "(no abstract)", r["abs_path"] or "-", stop2,
           r["abs_calculator"] or "-", "; ".join(filter(None, [a.get("note", ""), notes_by_id.get(a["id"], "")]))]
    for j, v in enumerate(row, 1):
        c = ws.cell(row=i, column=j, value=v)
        c.font = INPUT_FONT if 2 <= j <= 8 else BODY_FONT
        c.alignment, c.border = WRAP, BORDER
    for j in (14, 18):
        v = ws.cell(row=i, column=j).value
        if v in VERDICT_FILL:
            ws.cell(row=i, column=j).fill = PatternFill("solid", fgColor=VERDICT_FILL[v])
n_last = len(articles) + 1
ws.auto_filter.ref = f"A1:{get_column_letter(len(cols))}{n_last}"
ws["H1"].comment = Comment("The study type the article itself reports (the owner's entry). The expected route is chosen from it "
                           "(sheet Expected routes).", "battery")
ws["K1"].comment = Comment("Automatic comparison of the entry with the PubMed record: year, authors, publication type. "
                           "Listed for a look; it does not change the verdict.", "battery")

# --- Summary (formulas over the Articles sheet) -----------------------------------------------------------------------------
sm = wb.create_sheet("Summary", 0)
sm.column_dimensions["A"].width = 34
for col in "BCDE":
    sm.column_dimensions[col].width = 18
sm["A1"] = "Study design guide: test against published articles"
sm["A1"].font = TITLE_FONT
sm["A2"] = "Counts and hit rates are formulas over the Articles sheet; they update when rows are added there."
sm["A2"].font = Font(name=FONT, italic=True, color="595959")
rng_t = f"Articles!$N$2:$N${n_last}"
rng_a = f"Articles!$R$2:$R${n_last}"
hdr = ["Verdict", "Title only", "Title + abstract"]
for j, h in enumerate(hdr, 1):
    c = sm.cell(row=4, column=j, value=h)
    c.font, c.fill, c.border = HEAD_FONT, HEAD_FILL, BORDER
verdicts = RIGHT + ["Wrong route", "No route"]
for k, v in enumerate(verdicts, 5):
    sm.cell(row=k, column=1, value=v).font = BODY_FONT
    sm.cell(row=k, column=2, value=f'=COUNTIF({rng_t},A{k})')
    sm.cell(row=k, column=3, value=f'=COUNTIF({rng_a},A{k})')
    for j in (1, 2, 3):
        sm.cell(row=k, column=j).border = BORDER
        sm.cell(row=k, column=j).font = BODY_FONT
    sm.cell(row=k, column=1).fill = PatternFill("solid", fgColor=VERDICT_FILL[v])
k_tot = 5 + len(verdicts)
sm.cell(row=k_tot, column=1, value="Articles tested").font = BOLD
sm.cell(row=k_tot, column=2, value=f"=SUM(B5:B{k_tot - 1})").font = BOLD
sm.cell(row=k_tot, column=3, value=f"=SUM(C5:C{k_tot - 1})").font = BOLD
sm.cell(row=k_tot + 1, column=1, value="Right (any of the five right verdicts)").font = BOLD
sm.cell(row=k_tot + 1, column=2, value=f"=SUM(B5:B{4 + len(RIGHT)})").font = BOLD
sm.cell(row=k_tot + 1, column=3, value=f"=SUM(C5:C{4 + len(RIGHT)})").font = BOLD
sm.cell(row=k_tot + 2, column=1, value="Hit rate").font = BOLD
for col in "BC":
    c = sm[f"{col}{k_tot + 2}"]
    c.value = f"=IF({col}{k_tot}=0,0,{col}{k_tot + 1}/{col}{k_tot})"
    c.number_format = "0.0%"
    c.font = BOLD
sm.cell(row=k_tot + 3, column=1, value="Reached the exact end point").font = BODY_FONT
for col in "BC":
    c = sm[f"{col}{k_tot + 3}"]
    c.value = f"=IF({col}{k_tot}=0,0,({col}5+{col}8)/{col}{k_tot})"
    c.number_format = "0.0%"
for rr in range(k_tot, k_tot + 4):
    for j in (1, 2, 3):
        sm.cell(row=rr, column=j).border = BORDER
sm.cell(row=k_tot + 4, column=1, value='"Title + abstract" counts only articles with an abstract in PubMed.').font = Font(name=FONT, italic=True, color="595959")

# by study type
r0 = k_tot + 7
sm.cell(row=r0 - 1, column=1, value="By study type").font = BOLD
for j, h in enumerate(["Study type (as reported)", "Articles", "Right: title only", "Right: title + abstract"], 1):
    c = sm.cell(row=r0, column=j, value=h)
    c.font, c.fill, c.border = HEAD_FONT, HEAD_FILL, BORDER
types = sorted({a["study_type"] for a in articles})
rng_s = f"Articles!$H$2:$H${n_last}"
for k, t in enumerate(types, r0 + 1):
    sm.cell(row=k, column=1, value=t)
    sm.cell(row=k, column=2, value=f"=COUNTIF({rng_s},A{k})")
    sm.cell(row=k, column=3, value="=" + "+".join(f'COUNTIFS({rng_s},A{k},{rng_t},"{v}")' for v in RIGHT))
    sm.cell(row=k, column=4, value="=" + "+".join(f'COUNTIFS({rng_s},A{k},{rng_a},"{v}")' for v in RIGHT))
    for j in (1, 2, 3, 4):
        sm.cell(row=k, column=j).border = BORDER
        sm.cell(row=k, column=j).font = BODY_FONT

# by batch
rb = r0 + len(types) + 3
sm.cell(row=rb - 1, column=1, value="By batch").font = BOLD
for j, h in enumerate(["Batch", "Articles", "Right: title only", "Right: title + abstract", "With an abstract"], 1):
    c = sm.cell(row=rb, column=j, value=h)
    c.font, c.fill, c.border = HEAD_FONT, HEAD_FILL, BORDER
rng_b = f"Articles!$B$2:$B${n_last}"
for k, b in enumerate(sorted({a["batch"] for a in articles}), rb + 1):
    sm.cell(row=k, column=1, value=b)
    sm.cell(row=k, column=2, value=f"=COUNTIF({rng_b},A{k})")
    sm.cell(row=k, column=3, value="=" + "+".join(f'COUNTIFS({rng_b},A{k},{rng_t},"{v}")' for v in RIGHT))
    sm.cell(row=k, column=4, value="=" + "+".join(f'COUNTIFS({rng_b},A{k},{rng_a},"{v}")' for v in RIGHT))
    sm.cell(row=k, column=5, value=f'=COUNTIF({rng_b},A{k})-COUNTIFS({rng_b},A{k},{rng_a},"(no abstract)")')
    for j in (1, 2, 3, 4, 5):
        sm.cell(row=k, column=j).border = BORDER
        sm.cell(row=k, column=j).font = BODY_FONT

# --- Expected routes --------------------------------------------------------------------------------------------------------
er = wb.create_sheet("Expected routes")
heads = [("Study type contains (pattern)", 34), ("First answer must be", 34), ("Key questions", 40), ("Their answers must contain", 30),
         ("Right end points (node ids)", 40), ("Not a study", 10), ("Expected route", 50), ("Calculator for this design?", 50)]
keys = ["study_type_pattern", "first_pattern", "key_questions", "key_answers", "end_pattern", "out_of_scope", "expected_route", "calculator_exists"]
for j, (h, w) in enumerate(heads, 1):
    c = er.cell(row=1, column=j, value=h)
    c.font, c.fill, c.border, c.alignment = HEAD_FONT, HEAD_FILL, BORDER, Alignment(wrap_text=True)
    er.column_dimensions[get_column_letter(j)].width = w
for i, rt in enumerate(routes, 2):
    for j, k in enumerate(keys, 1):
        c = er.cell(row=i, column=j, value=rt[k] or "-")
        c.font, c.alignment, c.border = BODY_FONT, WRAP, BORDER
er.freeze_panes = "A2"
er.cell(row=len(routes) + 3, column=1, value="The first rule whose pattern matches the study type is used. Patterns are regular expressions (case ignored).").font = Font(name=FONT, italic=True, color="595959")

# --- Gaps -------------------------------------------------------------------------------------------------------------------
gp = wb.create_sheet("Gaps")
gheads = [("Kind", 24), ("Article #", 10), ("What happened", 60), ("Proposed change", 60), ("Checklist item", 14), ("Status", 18)]
for j, (h, w) in enumerate(gheads, 1):
    c = gp.cell(row=1, column=j, value=h)
    c.font, c.fill, c.border = HEAD_FONT, HEAD_FILL, BORDER
    gp.column_dimensions[get_column_letter(j)].width = w
for i, g in enumerate(gaps, 2):
    for j, k in enumerate(["kind", "article_id", "what", "proposal", "checklist", "status"], 1):
        c = gp.cell(row=i, column=j, value=g[k] or "-")
        c.font, c.alignment, c.border = BODY_FONT, WRAP, BORDER

# --- Read me ----------------------------------------------------------------------------------------------------------------
rm = wb.create_sheet("Read me", 0)
rm.column_dimensions["A"].width = 26
rm.column_dimensions["B"].width = 110
rm["A1"] = "Testing the study design guide against published articles"
rm["A1"].font = TITLE_FONT
lines = [
    ("Purpose", "Checklist FIND-09 / FIND-10: does the guide's free-text reader take a published study to the right design and calculator?"),
    ("How it is run", "Each article is given to the guide twice: its title alone, and its title with the PubMed abstract. The guide either "
                      "reaches an end point (a design and, where one exists, a calculator), stops at a question the text does not answer "
                      "(the user would answer it), or finds no route."),
    ("Expected route", "Chosen from the study type the article reports (sheet Expected routes): the first answer the guide must give, the "
                       "key questions it must answer in a given way, and the end points that count as right."),
    ("Verdicts", "Right end point: reached an expected end point. Right route, then asks: every key question answered as expected, then a "
                 "question for the user. Right start, then asks: the expected first answer, then a question before the key ones. "
                 "Wrong route: a different first answer, a key question answered otherwise, or another end point. No route: nothing "
                 "recognised (\"Right: not a study\" when that is the expected outcome). Offers designs, incl. the right one: the "
                 "text fits several designs (\"determinants of ...\"), the guide lists them for the user to choose, and one of them "
                 "leads to the expected route."),
    ("PubMed check", "The entry is compared with the PubMed record (year, authors, publication type); differences are listed for a look "
                     "and do not change the verdict."),
    ("Colours", "Blue text: the owner's entries (Articles, columns B to H). Green: right. Yellow: right start only. Red: wrong or no route."),
    ("Adding articles", "Send the next titles (with DOI or PMID and the reported study type), or add rows to "
                        "tools/guide-validation/articles.csv; then run tools/guide-validation/run.R and make_workbook.py. "
                        "Results are re-computed for all rows, so the hit rate before and after a change to the guide can be compared."),
    ("Articles without a DOI", "Batch 2 came as titles only: the PMID was found by a PubMed title search (Notes column) and the "
                               "authors, year and journal columns are left empty. Articles not found were tested on their title only. "
                               "A study protocol is scored as the design it plans (Notes column)."),
    ("History", "3 Dec 2026, batches 1 and 2 (66 articles): right from the title 60 of 66, from the title with the abstract 27 of 48. "
                "4 Dec 2026, after FIND-26, 27, 28 and 31 (a design the text states comes first; cross-sectional, case-fatality and "
                "registry wording): 66 of 66 and 47 of 48. After FIND-29 (a prognostic factor study option) and FIND-30 (a guideline is "
                "said to be no study): 66 of 66 and 48 of 48. The fixes were written from these articles, so later batches are the real test."),
    ("Source", "PubMed records via NCBI E-utilities (kept in tools/guide-validation/pubmed_cache.csv); guide: R/design_free_text.R."),
]
for i, (k, v) in enumerate(lines, 3):
    rm.cell(row=i, column=1, value=k).font = BOLD
    c = rm.cell(row=i, column=2, value=v)
    c.font, c.alignment = BODY_FONT, Alignment(wrap_text=True, vertical="top")
    rm.cell(row=i, column=1).alignment = Alignment(vertical="top")

for sheet in wb.worksheets:
    sheet.sheet_view.showGridLines = sheet.title not in ("Read me", "Summary")

OUT.parent.mkdir(parents=True, exist_ok=True)
wb.save(OUT)
print("wrote", OUT)
