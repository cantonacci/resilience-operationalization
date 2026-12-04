"""Shared formatting for the supplementary-table scripts: number formats and a Word layout with a
bold table number, an italic title, rules above and below the header and below the last row, and
a "Note." paragraph (landscape letter page, Times New Roman)."""
from docx import Document
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.shared import Inches, Pt
from docx.table import _Row

MINUS = "−"


# ---- number formats ------------------------------------------------------------
def num(x, d=2):
    s = f"{x:.{d}f}"
    if float(s) == 0:
        s = f"{0:.{d}f}"
    return s.replace("-", MINUS)


def nolead(x, d=2):
    """No leading zero, for statistics bounded by 1 (r, kappa, R-squared, Pillai's trace)."""
    s = num(x, d)
    return s.replace("0.", ".", 1) if abs(x) < 1 else s


def pval(p):
    return "< .001" if p < .001 else f"{p:.3f}".replace("0.", ".", 1)


def ci(b, lo, hi, d=2):
    return f"{num(b, d)} [{num(lo, d)}, {num(hi, d)}]"


# ---- document --------------------------------------------------------------------
def new_document():
    doc = Document()
    section = doc.sections[0]
    section.orientation = 1
    section.page_width, section.page_height = Inches(11), Inches(8.5)
    for side in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
        setattr(section, side, Inches(0.8))
    doc.styles["Normal"].font.name = "Times New Roman"
    doc.styles["Normal"].font.size = Pt(11)
    return doc


def para(doc, text, bold=False, italic=False, size=11, align=None, after=4):
    p = doc.add_paragraph()
    run = p.add_run(text); run.bold = bold; run.italic = italic; run.font.size = Pt(size)
    p.paragraph_format.space_after = Pt(after)
    if align:
        p.alignment = align
    return p


def heading(doc, number, title):
    para(doc, number, bold=True)
    para(doc, title, italic=True, after=6)


def note(doc, text):
    """`text` starts with 'Note.'; that word is set in italics."""
    assert text.startswith("Note.")
    p = doc.add_paragraph()
    p.paragraph_format.space_before = Pt(4)
    a = p.add_run("Note."); a.italic = True; a.font.size = Pt(9)
    b = p.add_run(text[len("Note."):]); b.font.size = Pt(9)
    return p


def rule(cell, edge):
    tc_pr = cell._tc.get_or_add_tcPr()
    borders = tc_pr.find(qn("w:tcBorders"))
    if borders is None:
        borders = OxmlElement("w:tcBorders"); tc_pr.append(borders)
    el = OxmlElement(f"w:{edge}")
    el.set(qn("w:val"), "single"); el.set(qn("w:sz"), "6"); el.set(qn("w:space"), "0"); el.set(qn("w:color"), "000000")
    borders.append(el)


def table(doc, header, rows, widths, size=8.5, left_cols=(0,), repeat_header=False):
    """A row whose cells after the first are all empty is a section row (italic, not indented).
    Columns listed in `left_cols` are left-aligned; the rest are centered."""
    tb = doc.add_table(rows=1 + len(rows), cols=len(header))
    tb.autofit = False
    for j, h in enumerate(header):
        c = tb.cell(0, j); c.width = Inches(widths[j])
        c.text = ""
        run = c.paragraphs[0].add_run(h); run.bold = True; run.font.size = Pt(size)
        c.paragraphs[0].alignment = WD_ALIGN_PARAGRAPH.LEFT if j in left_cols else WD_ALIGN_PARAGRAPH.CENTER
        rule(c, "top"); rule(c, "bottom")
    if repeat_header:                       # repeat the header row on every page of a long table
        tr_pr = tb.rows[0]._tr.get_or_add_trPr()
        el = OxmlElement("w:tblHeader"); el.set(qn("w:val"), "true"); tr_pr.append(el)
    for i, row in enumerate(rows, start=1):
        section = all(v == "" for v in row[1:])
        for j, v in enumerate(row):
            c = tb.cell(i, j); c.width = Inches(widths[j]); c.text = ""
            p = c.paragraphs[0]
            run = p.add_run(("" if (j > 0 or section) else "   ") + str(v)); run.font.size = Pt(size)
            run.italic = section and j == 0
            p.alignment = WD_ALIGN_PARAGRAPH.LEFT if j in left_cols else WD_ALIGN_PARAGRAPH.CENTER
            p.paragraph_format.space_after = Pt(0)
            if i == len(rows):
                rule(c, "bottom")
    return tb


def spanning_header(tb, spans, size=8):
    """Insert a row above the header whose cells span columns: spans = [(first_col, last_col, label), ...]."""
    top = tb.rows[0]._tr
    new = OxmlElement("w:tr")
    tb._tbl.insert(tb._tbl.index(top), new)
    row0 = _Row(new, tb)
    for _ in range(len(tb.columns)):
        tc = OxmlElement("w:tc"); tc.append(OxmlElement("w:p")); new.append(tc)
    cells = row0.cells
    for a, b, label in spans:
        c = cells[a].merge(cells[b])
        c.text = ""; run = c.paragraphs[0].add_run(label); run.bold = True; run.font.size = Pt(size)
        c.paragraphs[0].alignment = WD_ALIGN_PARAGRAPH.CENTER
    for c in row0.cells:
        rule(c, "top")
    return row0
