"""Build the STAT 411 report inside the official IEEE conference template (A4).

Uses the template's own styles (paper title, Author, Abstract, Keywords, Heading 1/2/5,
Body Text, figure caption, table head, table col head, table copy, references), so headings,
figure, table and reference numbers are added automatically by Word.
Input : content.json (from export_content.js), ../figures/*.png, ieee_template.docx
Output: STAT411_Term_Project_Report_IEEE.docx
"""
import copy
import json
import re
from pathlib import Path

import docx
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Inches, Pt

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
content = json.loads((HERE / "content.json").read_text(encoding="utf8"))

doc = docx.Document(str(HERE / "ieee_template.docx"))
body = doc.element.body
W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"

# ---- keep the template's section definitions, drop its sample text ----------------
sect_paras = [p for p in body.iter(W + "sectPr")]
sect_title = copy.deepcopy(sect_paras[0])   # 1 column, first page
sect_body = copy.deepcopy(sect_paras[3])    # 2 columns, IEEE body
for fr in sect_title.findall(W + "footerReference"):   # remove IEEE copyright placeholder footer
    sect_title.remove(fr)
for child in list(body):
    body.remove(child)
final = copy.deepcopy(sect_body)
for tp in final.findall(W + "titlePg"):
    final.remove(tp)
body.append(final)

STY = {st.name: st for st in doc.styles}


def S(name):
    return STY[name]


ROMAN = ["I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X"]


def roman_refs(text):
    return re.sub(r"\bTable (\d+)", lambda m: "Table " + ROMAN[int(m.group(1)) - 1], text)


def add_runs(par, text, size=None):
    """**bold** and ~italic~ markup -> runs."""
    bold = ital = False
    buf = ""

    def flush():
        nonlocal buf
        if buf:
            r = par.add_run(buf)
            r.bold = bold or None
            r.italic = ital or None
            if size:
                r.font.size = Pt(size)
            buf = ""

    i = 0
    while i < len(text):
        if text.startswith("**", i):
            flush(); bold = not bold; i += 2; continue
        if text[i] == "~":
            flush(); ital = not ital; i += 1; continue
        buf += text[i]; i += 1
    flush()


def para(style, text="", size=None):
    p = doc.add_paragraph(style=S(style))
    add_runs(p, roman_refs(text), size)
    return p


def section_break(sectpr):
    p = doc.add_paragraph()
    p._p.get_or_add_pPr().append(copy.deepcopy(sectpr))


def set_cell_borders(cell, top=False, bottom=False):
    tcPr = cell._tc.get_or_add_tcPr()
    b = OxmlElement("w:tcBorders")
    for side, on in (("top", top), ("bottom", bottom)):
        e = OxmlElement(f"w:{side}")
        e.set(qn("w:val"), "single" if on else "nil")
        if on:
            e.set(qn("w:sz"), "4"); e.set(qn("w:color"), "000000")
        b.append(e)
    tcPr.append(b)


COLW_TW = 4880          # column width in twips (244 pt)


def add_table(caption, header, rows, widths):
    para("table head", caption)
    small = len(header) >= 6
    tb = doc.add_table(rows=len(rows) + 1, cols=len(header))
    tb.alignment = 1
    tot = sum(widths)
    tw = [int(w / tot * COLW_TW) for w in widths]
    for ri, row in enumerate([header] + rows):
        tr = tb.rows[ri]._tr
        trPr = tr.get_or_add_trPr()
        if ri == 0:
            h = OxmlElement("w:tblHeader"); h.set(qn("w:val"), "true"); trPr.append(h)
        cs = OxmlElement("w:cantSplit"); cs.set(qn("w:val"), "true"); trPr.append(cs)
        for ci, val in enumerate(row):
            cell = tb.rows[ri].cells[ci]
            cell.width = docx.shared.Twips(tw[ci])
            p = cell.paragraphs[0]
            p.style = S("table col head" if ri == 0 else "table copy")
            p.alignment = WD_ALIGN_PARAGRAPH.LEFT if ci == 0 else WD_ALIGN_PARAGRAPH.CENTER
            add_runs(p, str(val) if str(val) != "" else "–", 7 if small else None)
            set_cell_borders(cell, top=(ri == 0), bottom=(ri == 0 or ri == len(rows)))
    # fixed layout with the given widths
    tblPr = tb._tbl.tblPr
    lay = OxmlElement("w:tblLayout"); lay.set(qn("w:type"), "fixed")
    mar = OxmlElement("w:tblCellMar")
    for side in ("left", "right"):
        e = OxmlElement(f"w:{side}"); e.set(qn("w:w"), "30"); e.set(qn("w:type"), "dxa"); mar.append(e)
    look = tblPr.find(qn("w:tblLook"))
    if look is not None:          # schema order: ... tblLayout, tblCellMar, tblLook
        look.addprevious(lay); look.addprevious(mar)
    else:
        tblPr.append(lay); tblPr.append(mar)
    grid = tb._tbl.tblGrid
    for gc, w in zip(grid.findall(qn("w:gridCol")), tw):
        gc.set(qn("w:w"), str(w))
    sp = doc.add_paragraph()
    sp.paragraph_format.space_after = Pt(0); sp.paragraph_format.space_before = Pt(0)
    sp.paragraph_format.line_spacing = Pt(4)


def add_figure(file, caption):
    p = doc.add_paragraph()
    p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p.paragraph_format.keep_with_next = True
    p.paragraph_format.first_line_indent = Pt(0)
    p.add_run().add_picture(str(ROOT / "figures" / file), width=Inches(3.35))
    para("figure caption", caption)


# ---- title block (1 column) ------------------------------------------------------
para("paper title", "Early Identification of Students at Risk of Failing Secondary-School Mathematics: "
     "A Statistical Data-Mining Pipeline on the UCI Student Performance Data")
a = doc.add_paragraph(style=S("Author"))
lines = [("[Student Name Surname]", False), ("Department of Statistics", True),
         ("Middle East Technical University", False), ("Ankara, Türkiye", False),
         ("Student ID: [Student ID] — STAT 411 Term Project", False)]
for i, (txt, it) in enumerate(lines):
    r = a.add_run(txt); r.italic = it or None; r.font.size = Pt(9)
    if i < len(lines) - 1:
        r.add_break()
section_break(sect_title)

# ---- body (2 columns) --------------------------------------------------------------
for item in content["body"]:
    t = item["type"]
    if t == "p":
        text, o = item["text"], item.get("o", {})
        if text.startswith("**~Abstract~—"):
            p = doc.add_paragraph(style=S("Abstract"))
            r = p.add_run("Abstract"); r.italic = True
            p.add_run("—" + text[len("**~Abstract~—"):].rstrip("*"))
        elif text.startswith("**~Index Terms~—"):
            p = doc.add_paragraph(style=S("Keywords"))
            p.add_run("Keywords—" + text[len("**~Index Terms~—"):].rstrip("*").rstrip("."))
        elif o.get("size") and o["size"] <= 16:          # table note
            p = para("table copy", text)
            p.paragraph_format.space_after = Pt(6)
        else:
            para("Body Text", text)
    elif t == "h1":
        if item["text"] in ("AI Tool Usage Statement", "Reproducibility"):
            para("Heading 5", item["text"])
        else:
            para("Heading 1", item["text"])
    elif t == "h2":
        para("Heading 2", re.sub(r"^[A-H]\. ", "", item["text"]))
    elif t == "fig":
        add_figure(item["file"], item["caption"])
    elif t == "table":
        add_table(item["caption"], item["header"], item["rows"], item["widths"])

para("Heading 5", "References")
for ref in content["refs"]:
    para("references", ref)

out = HERE / "STAT411_Term_Project_Report_IEEE.docx"
doc.save(str(out))

# --- reorder children of <w:lvl> in numbering.xml to the schema order (template conversion left one out of order)
import zipfile, shutil
from lxml import etree
ORDER = ["start", "numFmt", "lvlRestart", "pStyle", "isLgl", "suff", "lvlText", "lvlPicBulletId",
         "legacy", "lvlJc", "pPr", "rPr"]
tmp = out.with_suffix(".tmp.docx")
with zipfile.ZipFile(out) as zin, zipfile.ZipFile(tmp, "w", zipfile.ZIP_DEFLATED) as zout:
    for info in zin.infolist():
        data = zin.read(info.filename)
        if info.filename == "word/numbering.xml":
            root = etree.fromstring(data)
            for lvl in root.iter(W + "lvl"):
                kids = list(lvl)
                kids.sort(key=lambda e: ORDER.index(etree.QName(e).localname) if etree.QName(e).localname in ORDER else 99)
                for k in kids:
                    lvl.remove(k)
                for k in kids:
                    lvl.append(k)
            data = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
        zout.writestr(info, data)
shutil.move(tmp, out)
print("saved", out)
