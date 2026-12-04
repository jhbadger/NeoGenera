#!/usr/bin/env python3
"""Regenerate the Excel test fixtures (tests/data/tiny.xlsx, tests/data/handmade.xlsx) used by tests/lisp/xlsx-tests.lisp.

tiny.xlsx is written by openpyxl (so it has what Excel files have: shared strings, deflated parts) and needs `pip install openpyxl`.
handmade.xlsx is assembled with the standard library: inline strings, booleans, errors, entities, sparse rows, a stored (uncompressed)
part, cells without references.
"""
import os, zipfile
here = os.path.dirname(os.path.abspath(__file__))

def tiny():
    import openpyxl
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = "Samples"
    # table 1: A1:D6, table 2: A10:B13, table 3: F1:G3 (side by side with table 1)
    for r in [("Sample", "Count", "Ratio", "Note"),
              ("S1", 10, 0.5, "alpha & beta"),
              ("S2", 20, 1.5, None),
              ("S3", 30, 2.25, "x"),
              ("S4", None, 3, "<tag>"),
              ("S5", 50, 4, "ünï")]:
        ws.append(r)
    ws.append([]); ws.append([]); ws.append([])
    for r in [("Gene", "Expr"), ("g1", 1), ("g2", 2), ("g3", 3)]:
        ws.append(r)
    for i, r in enumerate([("Key", "Val"), ("k1", 100), ("k2", 200)]):
        ws.cell(row=1 + i, column=6, value=r[0]); ws.cell(row=1 + i, column=7, value=r[1])
    ws2 = wb.create_sheet("Counts")
    ws2["A1"] = "A title that is not part of the table"
    ws2.append([])
    ws2.append([None, "a", "b", "c"])
    for i in range(1, 5):
        ws2.append([None, i, i * i, i * 0.5])
    ws3 = wb.create_sheet("Big")
    ws3.append(["n", "sq", "name", "half"])
    for n in range(1, 401):
        ws3.append([n, n * n, "item%d" % (n % 17), n * 0.5])
    wb.save(os.path.join(here, "tiny.xlsx"))

CT = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/></Types>"""
RELS = """<?xml version="1.0" encoding="UTF-8"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>"""
WB = """<?xml version="1.0" encoding="UTF-8"?>
<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets><sheet name="First" sheetId="1" r:id="rId1"/><sheet name="Second one" sheetId="7" r:id="rId2"/></sheets></workbook>"""
WBRELS = """<?xml version="1.0" encoding="UTF-8"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="/xl/worksheets/sheet2.xml"/><Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings" Target="sharedStrings.xml"/></Relationships>"""
SST = """<?xml version="1.0" encoding="UTF-8"?>
<sst xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" count="3" uniqueCount="3"><si><t>name</t></si><si><r><rPr><b/></rPr><t>Rich </t></r><r><t xml:space="preserve">text</t></r><rPh sb="0" eb="1"><t>IGNORED</t></rPh></si><si><t>a&amp;b&#x20;c_x000D_</t></si></sst>"""
SHEET1 = """<?xml version="1.0" encoding="UTF-8"?>
<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>
<row r="2"><c r="C2" t="s"><v>0</v></c><c r="D2" t="inlineStr"><is><t>inline</t></is></c><c r="E2" t="s"><v>1</v></c></row>
<row r="3"><c r="C3"><v>1</v></c><c r="D3" t="b"><v>1</v></c><c r="E3" t="s"><v>2</v></c></row>
<row r="4"><c r="C4"><v>2.5</v></c><c r="D4" t="b"><v>0</v></c><c r="E4" t="e"><v>#N/A</v></c></row>
<row r="6"><c r="C6"><v>1E-3</v></c><c r="D6" t="str"><f>A1&amp;B1</f><v>formula text</v></c></row>
<row><c><v>7</v></c><c><v>8</v></c></row>
</sheetData></worksheet>"""
SHEET2 = """<?xml version="1.0" encoding="UTF-8"?>
<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData><row r="1"><c r="A1"><v>10</v></c><c r="B1"><v>20</v></c></row><row r="2"><c r="A2"><v>30</v></c><c r="B2"><v>40</v></c></row></sheetData></worksheet>"""

def handmade():
    with zipfile.ZipFile(os.path.join(here, "handmade.xlsx"), "w") as z:
        z.writestr("[Content_Types].xml", CT, zipfile.ZIP_DEFLATED)
        z.writestr("_rels/.rels", RELS, zipfile.ZIP_DEFLATED)
        z.writestr("xl/workbook.xml", WB, zipfile.ZIP_DEFLATED)
        z.writestr("xl/_rels/workbook.xml.rels", WBRELS, zipfile.ZIP_DEFLATED)
        z.writestr("xl/sharedStrings.xml", SST, zipfile.ZIP_STORED)       # a stored part
        z.writestr("xl/worksheets/sheet1.xml", SHEET1, zipfile.ZIP_DEFLATED)
        z.writestr("xl/worksheets/sheet2.xml", SHEET2, zipfile.ZIP_DEFLATED)

tiny()
handmade()
