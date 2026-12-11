#!/usr/bin/env python3
"""Makes the EPUB fixtures for tests/lisp/epub-tests.lisp (needs Pillow): sample.epub (EPUB 3, navigation document, nested
folders-free layout, every image type the reader decodes) and sample-ncx.epub (EPUB 2, NCX, chapters and images in sub-folders,
a percent-encoded file name).  Run:  python3 tests/data/make-test-epubs.py"""
import io, os, zipfile
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))

def quadrants(w=64, h=48):
    im = Image.new("RGB", (w, h))
    d = ImageDraw.Draw(im)
    d.rectangle([0, 0, w // 2 - 1, h // 2 - 1], fill=(220, 30, 30))
    d.rectangle([w // 2, 0, w - 1, h // 2 - 1], fill=(30, 200, 30))
    d.rectangle([0, h // 2, w // 2 - 1, h - 1], fill=(30, 30, 220))
    d.rectangle([w // 2, h // 2, w - 1, h - 1], fill=(230, 230, 40))
    return im

def save(im, fmt, **kw):
    b = io.BytesIO(); im.save(b, fmt, **kw); return b.getvalue()

CONTAINER = """<?xml version="1.0"?>
<container version="1.0" xmlns="urn:oasis:names:tc:opendocument:xmlns:container">
<rootfiles><rootfile full-path="%s" media-type="application/oebps-package+xml"/></rootfiles></container>"""

def xhtml(title, body):
    return ('<?xml version="1.0" encoding="utf-8"?>\n<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.1//EN" "http://www.w3.org/TR/xhtml11/DTD/xhtml11.dtd">\n'
            '<html xmlns="http://www.w3.org/1999/xhtml" xmlns:epub="http://www.idpf.org/2007/ops"><head><title>%s</title>'
            '<style>p { color: red }</style></head><body>%s</body></html>' % (title, body))

LOREM = ("The quick brown fox jumps over the lazy dog, and then it keeps running through the long grass &mdash; past the old mill, "
         "past the caf&eacute; with the green door, until the whole afternoon had gone and the light was low.")

def build(path, files):
    with zipfile.ZipFile(path, "w") as z:
        z.writestr("mimetype", "application/epub+zip", compress_type=zipfile.ZIP_STORED)
        for name, data in files:
            z.writestr(name, data, compress_type=zipfile.ZIP_DEFLATED)

def sample():
    q = quadrants()
    gray = Image.new("L", (40, 40), 90); ImageDraw.Draw(gray).rectangle([0, 0, 19, 39], fill=200)
    rgba = Image.new("RGBA", (32, 32), (0, 0, 0, 0)); ImageDraw.Draw(rgba).rectangle([8, 8, 23, 23], fill=(200, 0, 200, 255))
    pal = q.convert("P", palette=Image.ADAPTIVE, colors=8)
    big = Image.new("RGB", (640, 480))
    px = big.load()
    for y in range(480):
        for x in range(640):
            px[x, y] = (x * 255 // 639, y * 255 // 479, 128)
    ch1 = xhtml("One", """<h1 id="top">Chapter One</h1>
<p>%s</p>
<p>Second paragraph with <em>emphasis</em>, <b>bold</b> and a<br/>line break.</p>
<h2 id="sec2">A second heading</h2>
<ul><li>apples</li><li>pears<ul><li>conference</li></ul></li><li>plums</li></ul>
<ol><li>first</li><li>second</li></ol>
<blockquote><p>To be, or not to be, that is the question.</p></blockquote>
<pre>  indented
    code   here</pre>
<table><tr><th>Name</th><th>Qty</th></tr><tr><td>Fig</td><td>3</td></tr></table>
<hr/><p id="end1">The end of chapter one.</p>""" % LOREM)
    ch2 = xhtml("Pictures", """<h2 id="pics">Pictures</h2>
<p><img src="images/quad.png" alt="Four quadrants"/></p>
<p><img src="images/quad.jpg" alt="JPEG quadrants"/></p>
<p><img src="images/gray.jpg" alt="Gray JPEG"/></p>
<p><img src="images/pal.png" alt="Palette PNG"/></p>
<p><img src="images/rgba.png" alt="RGBA PNG"/></p>
<p><img src="images/quad.gif" alt="GIF"/></p>
<p><img src="images/gradient.jpg" alt="Big gradient"/></p>
<p><img src="images/missing.png" alt="Not there"/></p>
<p>After the pictures.</p>""")
    twice = "today\u2019s \u201cquote\u201d caf\u00e9\u00a0au lait".encode("utf-8").decode("latin-1")   # text encoded twice, as some books are
    ch3 = xhtml("Last", "<h1>Last words</h1><p>Nothing more to say about the needle in the haystack. It\u2019s na\u00efve \u2014 \u4e2d\u6587.</p><p>%s</p>" % twice)
    nav = xhtml("Contents", """<nav epub:type="toc"><h1>Contents</h1><ol>
<li><a href="ch1.xhtml">Chapter One</a><ol><li><a href="ch1.xhtml#sec2">A second heading</a></li></ol></li>
<li><a href="ch2.xhtml#pics">Pictures</a></li><li><a href="ch3.xhtml">Last words</a></li></ol></nav>""")
    opf = """<?xml version="1.0"?>
<package xmlns="http://www.idpf.org/2007/opf" version="3.0" unique-identifier="id">
<metadata xmlns:dc="http://purl.org/dc/elements/1.1/"><dc:title>Sample Book</dc:title><dc:creator>A. Writer</dc:creator><dc:identifier id="id">x</dc:identifier></metadata>
<manifest><item id="nav" href="nav.xhtml" media-type="application/xhtml+xml" properties="nav"/>
<item id="c1" href="ch1.xhtml" media-type="application/xhtml+xml"/><item id="c2" href="ch2.xhtml" media-type="application/xhtml+xml"/>
<item id="c3" href="ch3.xhtml" media-type="application/xhtml+xml"/>
<item id="i1" href="images/quad.png" media-type="image/png"/></manifest>
<spine><itemref idref="c1"/><itemref idref="c2"/><itemref idref="c3"/></spine></package>"""
    build(os.path.join(HERE, "sample.epub"), [
        ("META-INF/container.xml", CONTAINER % "OEBPS/content.opf"), ("OEBPS/content.opf", opf), ("OEBPS/nav.xhtml", nav),
        ("OEBPS/ch1.xhtml", ch1), ("OEBPS/ch2.xhtml", ch2), ("OEBPS/ch3.xhtml", ch3),
        ("OEBPS/images/quad.png", save(q, "PNG")), ("OEBPS/images/quad.jpg", save(q, "JPEG", quality=95, subsampling=2)),
        ("OEBPS/images/gray.jpg", save(gray, "JPEG", quality=95)), ("OEBPS/images/pal.png", save(pal, "PNG")),
        ("OEBPS/images/rgba.png", save(rgba, "PNG")), ("OEBPS/images/quad.gif", save(q.convert("P"), "GIF")),
        ("OEBPS/images/gradient.jpg", save(big, "JPEG", quality=90, subsampling=0))])

def sample_ncx():
    pic = save(quadrants(32, 32), "PNG")
    c1 = xhtml("A", '<h1>Alpha</h1><p>First chapter text.</p><p id="mid">Middle anchor.</p><p><img src="../images/my%20pic.png" alt="spaced name"/></p>')
    c2 = xhtml("B", "<h1>Beta</h1><p>Second chapter text.</p>")
    ncx = """<?xml version="1.0"?><ncx xmlns="http://www.daisy.org/z3986/2005/ncx/" version="2005-1"><navMap>
<navPoint id="n1" playOrder="1"><navLabel><text>Alpha</text></navLabel><content src="text/c1.xhtml"/>
<navPoint id="n2" playOrder="2"><navLabel><text>Middle</text></navLabel><content src="text/c1.xhtml#mid"/></navPoint></navPoint>
<navPoint id="n3" playOrder="3"><navLabel><text>Beta</text></navLabel><content src="text/c2.xhtml"/></navPoint></navMap></ncx>"""
    opf = """<?xml version="1.0"?><package xmlns="http://www.idpf.org/2007/opf" version="2.0"><metadata xmlns:dc="http://purl.org/dc/elements/1.1/">
<dc:title>NCX Book</dc:title></metadata><manifest><item id="ncx" href="toc.ncx" media-type="application/x-dtbncx+xml"/>
<item id="a" href="text/c1.xhtml" media-type="application/xhtml+xml"/><item id="b" href="text/c2.xhtml" media-type="application/xhtml+xml"/></manifest>
<spine toc="ncx"><itemref idref="a"/><itemref idref="b"/></spine></package>"""
    build(os.path.join(HERE, "sample-ncx.epub"), [
        ("META-INF/container.xml", CONTAINER % "OEBPS/content.opf"), ("OEBPS/content.opf", opf), ("OEBPS/toc.ncx", ncx),
        ("OEBPS/text/c1.xhtml", c1), ("OEBPS/text/c2.xhtml", c2), ("OEBPS/images/my pic.png", pic)])

if __name__ == "__main__":
    sample(); sample_ncx(); print("wrote", HERE)
