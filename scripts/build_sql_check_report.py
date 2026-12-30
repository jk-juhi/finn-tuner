"""
Checks every before/after SQL pair in sql/ and writes the results to a Word file.

Run from the project root (paths are relative to it):
    python3 -I scripts/build_sql_check_report.py

No Snowflake, no VPN, no third-party packages. The .docx is written by hand
(a .docx is just a zip of XML files), because python-docx is not installed here.

Three things are checked:
  1. COLUMNS   the RETURNS TABLE list: same names and types before and after?
  2. ORDER     does the outer SELECT list its columns in the same order as the
               RETURNS TABLE list? A SQL table function maps SELECT to RETURNS
               by POSITION, not by name, so a mismatch silently swaps values.
  3. VALIDATION the rows already in data/tests_validate_queries.csv.
"""
import csv
import glob
import os
import re
import zipfile
import datetime
from xml.sax.saxutils import escape

BEFORE_DIR = "sql/before"
AFTER_DIR = "sql/after"
VALIDATION_CSV = "data/tests_validate_queries.csv"
OUT_FILE = "Dolphin SQL Verification Results.docx"


# ---------------------------------------------------------------- SQL parsing

def split_top(text, sep=","):
    """Split on sep, but only where we are not inside brackets."""
    parts = []
    depth = 0
    current = ""
    for ch in text:
        if ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
        if ch == sep and depth == 0:
            parts.append(current)
            current = ""
        else:
            current += ch
    parts.append(current)
    return parts


def read_returns(sql):
    """Return ([(name, type), ...], index just after the RETURNS TABLE list)."""
    m = re.search(r"RETURNS\s+TABLE\s*\(", sql, re.I)
    start = m.end()
    depth = 1
    i = start
    while depth > 0:
        if sql[i] == "(":
            depth += 1
        elif sql[i] == ")":
            depth -= 1
        i += 1
    inner = sql[start:i - 1]
    cols = []
    for piece in split_top(inner):
        if not piece.strip():
            continue
        mm = re.match(r'\s*"?([A-Za-z0-9_]+)"?\s+(.*)', piece.strip(), re.S)
        cols.append((mm.group(1).upper(), re.sub(r"\s+", " ", mm.group(2)).upper()))
    return cols, i


def clean_body(sql, start):
    """Function body with the outer quotes undone and comments/strings removed."""
    m = re.search(r"\bAS\b\s*('|\$\$)", sql[start:], re.I)
    quote = m.group(1)
    body = sql[start + m.end():]
    if quote == "'":
        body = body.rstrip().rstrip(";").rstrip()
        body = body[:body.rfind("'")]
        body = body.replace("''", "'")
    else:
        body = body[:body.rfind("$$")]
    body = re.sub(r"/\*.*?\*/", " ", body, flags=re.S)
    body = re.sub(r"--[^\n]*", " ", body)
    body = re.sub(r"'(?:[^']|'')*'", "'S'", body)
    return body


def top_level_selects(body):
    """The column list of every SELECT that is not inside brackets."""
    found = []
    depth = 0
    select_start = None
    for m in re.finditer(r"\(|\)|\bSELECT\b|\bFROM\b", body, re.I):
        tok = m.group().upper()
        if tok == "(":
            depth += 1
        elif tok == ")":
            depth -= 1
        elif tok == "SELECT" and depth == 0:
            select_start = m.end()
        elif tok == "FROM" and depth == 0 and select_start is not None:
            found.append(body[select_start:m.start()])
            select_start = None
    return found


def output_name(expr):
    """The name a SELECT item will have: its alias, else its last identifier."""
    e = expr.strip()
    m = re.search(r'\bAS\s+"?([A-Za-z0-9_]+)"?\s*$', e, re.I)
    if m:
        return m.group(1).upper()
    if e == "*" or e.endswith(".*"):
        return "*"
    m = re.search(r'(?:^|\.)"?([A-Za-z0-9_]+)"?\s*$', e)
    if m:
        return m.group(1).upper()
    return "?"


def analyse_file(path):
    sql = open(path, encoding="utf-8", errors="replace").read()
    returns, end = read_returns(sql)
    body = clean_body(sql, end)
    selects = top_level_selects(body)
    select_names = [[output_name(x) for x in split_top(s) if x.strip()] for s in selects]
    return returns, select_names


def order_problem(returns, select_names):
    """None if the SELECT matches RETURNS by position, else a short description."""
    declared = [name for name, _ in returns]
    if not select_names:
        return "could not find a top-level SELECT"
    for names in select_names:
        if "*" in names:
            return "SELECT * - cannot compare by position"
        if names != declared:
            if len(names) != len(declared):
                return "SELECT has %d columns, RETURNS has %d" % (len(names), len(declared))
            bad = [i for i in range(len(declared)) if names[i] != declared[i]]
            return "; ".join("position %d: RETURNS %s, SELECT %s" % (i + 1, declared[i], names[i]) for i in bad)
    return None


# ------------------------------------------------------------ validation CSV

def read_validation():
    rows = list(csv.DictReader(open(VALIDATION_CSV, encoding="utf-8-sig")))
    queries = []
    for r in rows:
        if r["Query_Name"] not in queries:
            queries.append(r["Query_Name"])
    table = []
    for q in queries:
        mine = [r for r in rows if r["Query_Name"] == q]

        def status(check):
            for r in mine:
                if r["Check_Type"] == check:
                    return r["Status"]
            return "-"

        def values(check):
            for r in mine:
                if r["Check_Type"] == check:
                    return r["Old_Value"], r["New_Value"]
            return "", ""

        old_rows, new_rows = values("ROW_COUNT_CHECK")
        table.append([q, old_rows + " / " + new_rows, status("COLUMN_NAME_CHECK"),
                      status("FULL_DATA_CHECK"), status("OVERALL_RESULT")])
    studies = sorted(set(r["Study"] for r in rows))
    stamps = sorted(set(r["Timestamp"][:10] for r in rows))
    return table, studies, stamps


# ------------------------------------------------------------- docx writing

def run(text, bold=False, italic=False, size=None, mono=False, color=None):
    props = ""
    if bold:
        props += "<w:b/>"
    if italic:
        props += "<w:i/>"
    if mono:
        props += '<w:rFonts w:ascii="Consolas" w:hAnsi="Consolas"/>'
    if color:
        props += '<w:color w:val="%s"/>' % color
    if size:
        props += '<w:sz w:val="%d"/>' % size
    return '<w:r><w:rPr>%s</w:rPr><w:t xml:space="preserve">%s</w:t></w:r>' % (props, escape(text))


def para(text="", style=None, bold=False, italic=False, size=None, mono=False, runs=None):
    ppr = '<w:pPr><w:pStyle w:val="%s"/></w:pPr>' % style if style else ""
    body = runs if runs is not None else run(text, bold, italic, size, mono)
    return "<w:p>%s%s</w:p>" % (ppr, body)


def bullet(text):
    return para(runs=run("•  " + text))


def table(header, rows, widths, status_col=None):
    """A grid table. Cells in status_col are coloured by their PASS/FAIL text."""
    def cell(text, width, bold=False, fill=None, color=None):
        shade = '<w:shd w:val="clear" w:color="auto" w:fill="%s"/>' % fill if fill else ""
        return ('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="dxa"/>%s</w:tcPr>%s</w:tc>'
                % (width, shade, para(runs=run(text, bold=bold, size=17, color=color))))

    xml = ('<w:tbl><w:tblPr><w:tblStyle w:val="TableGrid"/><w:tblW w:w="%d" w:type="dxa"/>'
           '<w:tblLayout w:type="fixed"/></w:tblPr><w:tblGrid>' % sum(widths))
    xml += "".join('<w:gridCol w:w="%d"/>' % w for w in widths) + "</w:tblGrid>"
    xml += "<w:tr><w:trPr><w:tblHeader/></w:trPr>"
    xml += "".join(cell(h, w, bold=True, fill="D9E2F3") for h, w in zip(header, widths)) + "</w:tr>"
    for r in rows:
        xml += "<w:tr>"
        for i, (text, w) in enumerate(zip(r, widths)):
            fill = None
            color = None
            if status_col is not None and i in status_col:
                if text in ("PASS", "OK", "MATCH"):
                    fill = "E2EFDA"
                elif text in ("FAIL", "MISMATCH", "DIFFERS"):
                    fill = "F8CBAD"
                elif text in ("WARNING",):
                    fill = "FFF2CC"
            xml += cell(text, w, fill=fill, color=color)
        xml += "</w:tr>"
    return xml + "</w:tbl>" + para("")


STYLES = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:sz w:val="21"/></w:rPr></w:rPrDefault>
<w:pPrDefault><w:pPr><w:spacing w:after="100" w:line="259" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>
<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
<w:style w:type="paragraph" w:styleId="Title"><w:name w:val="Title"/><w:basedOn w:val="Normal"/>
<w:pPr><w:spacing w:after="120"/></w:pPr><w:rPr><w:b/><w:sz w:val="40"/></w:rPr></w:style>
<w:style w:type="paragraph" w:styleId="Heading1"><w:name w:val="heading 1"/><w:basedOn w:val="Normal"/>
<w:pPr><w:keepNext/><w:spacing w:before="280" w:after="100"/><w:outlineLvl w:val="0"/></w:pPr><w:rPr><w:b/><w:sz w:val="30"/><w:color w:val="1F3864"/></w:rPr></w:style>
<w:style w:type="paragraph" w:styleId="Heading2"><w:name w:val="heading 2"/><w:basedOn w:val="Normal"/>
<w:pPr><w:keepNext/><w:spacing w:before="200" w:after="80"/><w:outlineLvl w:val="1"/></w:pPr><w:rPr><w:b/><w:sz w:val="25"/><w:color w:val="2F5496"/></w:rPr></w:style>
<w:style w:type="table" w:styleId="TableGrid"><w:name w:val="Table Grid"/>
<w:tblPr><w:tblBorders>
<w:top w:val="single" w:sz="4" w:color="999999"/><w:left w:val="single" w:sz="4" w:color="999999"/>
<w:bottom w:val="single" w:sz="4" w:color="999999"/><w:right w:val="single" w:sz="4" w:color="999999"/>
<w:insideH w:val="single" w:sz="4" w:color="999999"/><w:insideV w:val="single" w:sz="4" w:color="999999"/>
</w:tblBorders><w:tblCellMar><w:left w:w="70" w:type="dxa"/><w:right w:w="70" w:type="dxa"/></w:tblCellMar></w:tblPr></w:style>
</w:styles>"""

CONTENT_TYPES = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
<Default Extension="xml" ContentType="application/xml"/>
<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
<Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
</Types>"""

ROOT_RELS = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>"""

DOC_RELS = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>"""


def write_docx(path, body_xml):
    document = ('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
                '<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>'
                + body_xml +
                '<w:sectPr><w:pgSz w:w="11906" w:h="16838"/>'
                '<w:pgMar w:top="1134" w:right="1134" w:bottom="1134" w:left="1134" w:header="708" w:footer="708" w:gutter="0"/>'
                '</w:sectPr></w:body></w:document>')
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as z:
        z.writestr("[Content_Types].xml", CONTENT_TYPES)
        z.writestr("_rels/.rels", ROOT_RELS)
        z.writestr("word/document.xml", document)
        z.writestr("word/_rels/document.xml.rels", DOC_RELS)
        z.writestr("word/styles.xml", STYLES)


# --------------------------------------------------------------------- main

def main():
    before_files = sorted(glob.glob(BEFORE_DIR + "/*.sql"))
    after_names = sorted(os.path.basename(p) for p in glob.glob(AFTER_DIR + "/*.sql"))
    names = [os.path.basename(p) for p in before_files]
    if names != after_names:
        raise SystemExit("sql/before and sql/after hold different file names")

    pair_rows = []      # one row per pair
    problems = []       # (side, file, description)
    for name in names:
        b_returns, b_selects = analyse_file(os.path.join(BEFORE_DIR, name))
        a_returns, a_selects = analyse_file(os.path.join(AFTER_DIR, name))
        b_names = [n for n, _ in b_returns]
        a_names = [n for n, _ in a_returns]
        missing = [n for n in b_names if n not in a_names]
        added = [n for n in a_names if n not in b_names]
        retyped = [n for n, t in b_returns if n in a_names and dict(a_returns)[n] != t]
        same_set = not missing and not added and not retyped
        same_order = b_names == a_names
        b_problem = order_problem(b_returns, b_selects)
        a_problem = order_problem(a_returns, a_selects)
        if b_problem:
            problems.append(("before", name, b_problem))
        if a_problem:
            problems.append(("after", name, a_problem))
        pair_rows.append([
            name.replace(".sql", ""),
            "%d / %d" % (len(b_names), len(a_names)),
            "OK" if same_set else "DIFFERS",
            "OK" if same_order else "DIFFERS",
            "OK" if not b_problem else "MISMATCH",
            "OK" if not a_problem else "MISMATCH",
        ])

    validation, studies, stamps = read_validation()
    today = datetime.date.today().isoformat()

    d = []
    d.append(para("Dolphin SQL Verification Results", "Title"))
    d.append(para("Generated %s by scripts/build_sql_check_report.py. Scope: all 20 files "
                  "(10 in sql/before, 10 in sql/after)." % today, italic=True))

    d.append(para("Summary", "Heading1"))
    d.append(bullet("No optimized query removes, adds or retypes an output column. "
                    "All 10 pairs declare the same column names and types."))
    d.append(bullet("One real defect: sql/before/02_dolphin_unentered_pages.sql (the deployed function) lists ARM, COHORT "
                    "in its SELECT but declares COHORT, ARM in RETURNS TABLE. Snowflake maps by position, so the two "
                    "values are swapped in the output. The optimized rewrite does not have this defect."))
    d.append(bullet("One ordering difference: the rewrite of 02 declares ARM, COHORT where the deployed function declares "
                    "COHORT, ARM. The values are right, but the column positions differ from today's function."))
    d.append(bullet("One non-deterministic output: 10_dolphin_subjects builds a list of e-mail addresses with ARRAY_AGG and "
                    "no ORDER BY, on both sides. The order can change between runs, which shows up as row differences "
                    "in the validation harness. No data is lost."))
    d.append(bullet("No other file has a SELECT/RETURNS order mismatch (checked all 20)."))
    d.append(bullet("Row-level data loss could not be proven or excluded for the final SQL: the validation results are for one "
                    "study and predate the final files (see Limitations)."))

    d.append(para("1. Declared columns and column order, per pair", "Heading1"))
    d.append(para("Columns = number of columns before / after. Same names+types: every column exists on both sides with "
                  "the same type. Same order: RETURNS TABLE lists the same columns in the same order. "
                  "SELECT matches RETURNS: the outer SELECT lists its columns in the declared order (the bug check)."))
    d.append(table(["Pair", "Columns", "Same names + types", "Same RETURNS order", "SELECT matches RETURNS (before)",
                    "SELECT matches RETURNS (after)"],
                   pair_rows, [2400, 900, 1300, 1300, 1500, 1500], status_col=[2, 3, 4, 5]))

    d.append(para("2. Findings", "Heading1"))
    d.append(para("Finding 1 - COHORT and ARM swapped in the deployed UNENTERED_PAGES function", "Heading2"))
    for side, name, text in problems:
        d.append(bullet("%s/%s: %s" % (side, name, text)))
    d.append(para("RETURNS TABLE declares ... SUBJECT, COHORT, ARM, SUBJECT_STATUS ... but the outer SELECT reads "
                  "... SUBJECT, ARM, COHORT, SUBJECT_STATUS .... Both columns are VARCHAR, so nothing errors and the "
                  "headers look right; only the values are in the wrong columns."))
    d.append(para("Evidence from the validation run (study BO42353): old function returned COHORT = NULL, ARM = NAIVE COHORT; "
                  "new function returned COHORT = NAIVE COHORT, ARM = NULL. FULL_DATA_CHECK reports 175 distinct rows on each "
                  "side and 350 row differences = every row differs once on each side, which is exactly what a "
                  "two-column swap produces. The reported issue (YO45758) shows the same pattern: Cohort = 0, Arm = STAGE 1 PART A."))
    d.append(para("Fix (deployed function): swap the two lines in the outer SELECT so it reads COHORT, then ARM. "
                  "Fix (rewrite): to keep the signature identical to today's function, declare COHORT, ARM in RETURNS TABLE "
                  "and select ca.COHORT, ca.ARM in that order.", bold=True))

    d.append(para("Finding 2 - SUBJECTS e-mail list order is not deterministic", "Heading2"))
    d.append(para("Both sql/before/10_dolphin_subjects.sql and sql/after/10_dolphin_subjects.sql build the country-management "
                  "e-mail list with ARRAY_AGG(...) and no WITHIN GROUP (ORDER BY ...). Snowflake gives no order guarantee, "
                  "so the same addresses can come back in a different order on each run. In the validation run, "
                  "FULL_DATA_CHECK failed for SUBJECTS with 148 row differences on 83 distinct rows. The harness lists 50 "
                  "of them; after sorting the addresses inside each list, those 25 old-only and 25 new-only rows are identical. "
                  "The other 98 differences are not listed in the CSV, so they were not individually confirmed."))
    d.append(para("Fix: add WITHIN GROUP (ORDER BY email) to the ARRAY_AGG in both versions. That makes the output stable "
                  "and lets the equivalence check pass.", bold=True))

    d.append(para("3. Existing validation results", "Heading1"))
    d.append(para("From %s: study %s, run date %s. Row count is old / new. This run used the 14 query pairs of the earlier "
                  "configuration, not the 10 final files." % (VALIDATION_CSV, ", ".join(studies), ", ".join(stamps))))
    d.append(table(["Query", "Rows old / new", "Column names", "Full data check", "Overall"],
                   validation, [3000, 1600, 1600, 1700, 1400], status_col=[2, 3, 4]))
    d.append(para("Row counts match on every query for this study, so no rows were dropped there. The two FAIL results are "
                  "UNENTERED_PAGES (Finding 1) and SUBJECTS (Finding 2). The WARNING on UNENTERED_PAGES column names is the "
                  "ARM/COHORT order difference."))

    d.append(para("4. Limitations", "Heading1"))
    d.append(bullet("Validation covers one study (BO42353) only. A filter change can drop rows for other studies without "
                    "showing up here."))
    d.append(bullet("The validation rows are dated 7 Sep 2026; sql/before and sql/after were finalised on 13 Nov 2026. "
                    "The run pre-dates the current files, so it is evidence about the earlier rewrite, not proof about the final one. "
                    "Re-run scripts/tests_to_validate_queries.R (needs VPN) against the final functions, and on more than one study."))
    d.append(bullet("Queries that returned 0 rows for this study (%s) pass trivially: an empty result cannot show that "
                    "the rewrite keeps the right rows." % ", ".join(r[0] for r in validation if r[1] == "0 / 0")))
    d.append(bullet("The SELECT/RETURNS check compares column names by position. It cannot tell whether a column is "
                    "filled from the right source (for example, x AS ARM where x is really the cohort)."))
    d.append(bullet("This report does not compare WHERE clauses or joins, so it cannot say whether the rewrites filter "
                    "rows the same way. Only a data comparison on real studies can."))

    write_docx(OUT_FILE, "".join(d))
    print("wrote", OUT_FILE)
    for side, name, text in problems:
        print("PROBLEM", side, name, text)


main()
