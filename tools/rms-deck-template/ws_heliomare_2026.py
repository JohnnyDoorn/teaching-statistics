"""Workshop deck for Heliomare, a revalidation clinic (Tue 1 Dec 2026), built from St George's.

    python3 ws_heliomare_2026.py build [--questions]  # copy St George's, fix slide 18; --questions adds slide 37
    python3 ws_heliomare_2026.py qr <code> [png]  # swap the edu.nl QR (slides 2 and last); png = edu.nl's own download

St George's deck stays untouched. Since 1 Dec the "Your Questions" slide is off by default (his call:
a reminder for himself, kept on the planning board, WS-4). It answers Heliomare's intake questions
(SPSS syntax, duplicates, subsets, merging, missing data, imputation, select if), checked
against the JASP v0.99.0 source on 30 Nov 2026 (Batch.qml, dataexporter.cpp,
ComputeColumnWindow.qml, AnalysisFormExpander.qml, jaspSem/jaspFactor naAction).
"""
import copy, io, os, re, shutil, subprocess, sys, tempfile, zipfile
from pptx import Presentation
from pptx.util import Emu, Pt
from pptx.dml.color import RGBColor
from pptx.oxml.ns import qn

ROOT = os.path.expanduser('~/GitHubStuff/teaching-statistics/workshops')
SRC = os.path.join(ROOT, '2026-stgeorges', '2026-workshop.pptx')
OUT_DIR = os.path.join(ROOT, '2026-heliomare')
OUT = os.path.join(OUT_DIR, 'jasp-workshop-heliomare-2026.pptx')

NAVY = RGBColor(0x00, 0x33, 0x66)       # master body/title colour
BAND = RGBColor(0xE8, 0xF2, 0xFA)       # light blue, as the wave
WHITE = RGBColor(0xFF, 0xFF, 0xFF)
NO_STYLE_NO_GRID = '{2D5ABB26-0587-4C30-8999-92F81FD0307C}'

AFTER = 36   # insert after "Output Window in JASP", the last data-management slide

ROWS = [
    ('Use my SPSS syntax?',
     'No. The .jasp file stores the data and every setting. The R button shows each analysis as R syntax. '
     'Sync Data > Batch reruns a .jasp file on new data files.'),
    ('Find duplicate cases?',
     'R filter match(ID, ID) == seq(length(ID)) keeps the first row per ID (duplicated() is not allowed in JASP filters).'),
    ('Copy some variables to a new file?',
     'Delete the other columns, then File > Export Data (.csv). Export ignores the filter.'),
    ('Merge data files?',
     'Not yet. Merge beforehand, or paste rows or columns into the data editor.'),
    ('Missing value analysis?',
     'Descriptives counts missing values. Missing-value codes per variable. FIML in SEM and CFA.'),
    ('Multiple imputation?',
     'Not yet.'),
    ('Select if?',
     'Filter (drag and drop or R) applies to every analysis. The Compute window also takes a filter.'),
]
FOOTER = 'Multiple imputation (mice) and more data wrangling are on their way.'


def style_cell(cell, text, size, bold=False, color=NAVY, fill=None):
    cell.text = ''
    tf = cell.text_frame
    tf.word_wrap = True
    p = tf.paragraphs[0]
    r = p.add_run()
    r.text = text
    f = r.font
    f.size, f.bold, f.name = Pt(size), bold, 'Helvetica'
    f.color.rgb = color
    cell.margin_left = cell.margin_right = Emu(91440)
    cell.margin_top = cell.margin_bottom = Emu(45720)
    if fill is None:
        cell.fill.background()
    else:
        cell.fill.solid()
        cell.fill.fore_color.rgb = fill


def build(questions=False):
    os.makedirs(OUT_DIR, exist_ok=True)
    prs = Presentation(SRC)
    model = prs.slides[33]                      # slide 34, "Filtering Data"
    assert model.shapes.title.text == 'Filtering Data', model.shapes.title.text
    assert prs.slides[AFTER - 1].shapes.title.text == 'Output Window in JASP'

    # slide 18 typo (his note, 1 Dec): 100k monthly downloads, not "1000,000"
    fixed = 0
    for sh in prs.slides[17].shapes:
        if sh.has_text_frame:
            for p in sh.text_frame.paragraphs:
                for r in p.runs:
                    if r.text == '1000,000 monthly downloads':
                        r.text = '100,000 monthly downloads'
                    if r.text == '100,000 monthly downloads':
                        fixed += 1
    assert fixed == 1, fixed   # St George's pptx itself was fixed on 1 Dec too

    if questions:
        add_questions_slide(prs, model)
    prs.save(OUT)
    print('wrote', OUT, len(prs.slides), 'slides' + ('; Your Questions at %d' % (AFTER + 1) if questions else ''))


def add_questions_slide(prs, model):
    s = prs.slides.add_slide(model.slide_layout)
    s.shapes.title.text = 'Your Questions'
    for ph in list(s.placeholders):
        if ph.placeholder_format.idx != 0:
            ph._element.getparent().remove(ph._element)

    x, y, w = 1488017, 1420000, 9696451
    col0 = 3100000
    gf = s.shapes.add_table(len(ROWS) + 1, 2, Emu(x), Emu(y), Emu(w), Emu(400000))
    gf.name = 'Your Questions table'
    tbl = gf.table
    tbl.columns[0].width, tbl.columns[1].width = Emu(col0), Emu(w - col0)
    tblPr = tbl._tbl.tblPr
    tblPr.set('firstRow', '1'); tblPr.set('bandRow', '0')
    sid = tblPr.find(qn('a:tableStyleId'))
    if sid is None:
        sid = tblPr.makeelement(qn('a:tableStyleId'), {}); tblPr.append(sid)
    sid.text = NO_STYLE_NO_GRID

    style_cell(tbl.cell(0, 0), 'Your question', 17, bold=True, color=WHITE, fill=NAVY)
    style_cell(tbl.cell(0, 1), 'In JASP 0.99', 17, bold=True, color=WHITE, fill=NAVY)
    for i, (q, a) in enumerate(ROWS, start=1):
        fill = BAND if i % 2 == 0 else None
        style_cell(tbl.cell(i, 0), q, 16, bold=True, fill=fill)
        style_cell(tbl.cell(i, 1), a, 16, fill=fill)
    for r in tbl.rows:
        r.height = Emu(370000)

    tb = s.shapes.add_textbox(Emu(x), Emu(5960000), Emu(w), Emu(420000))
    tb.name = 'On their way'
    tb.text_frame.word_wrap = True
    r = tb.text_frame.paragraphs[0].add_run()
    r.text = FOOTER
    r.font.size, r.font.name, r.font.italic = Pt(18), 'Helvetica', True
    r.font.color.rgb = NAVY

    # move the new slide (last) to position AFTER (0-based index AFTER -> slide AFTER+1)
    lst = prs.slides._sldIdLst
    el = lst[-1]
    lst.remove(el)
    lst.insert(AFTER, el)


QR_SWIFT = r'''
import Foundation
import CoreImage
import AppKit
let args = CommandLine.arguments
let f = CIFilter(name: "CIQRCodeGenerator")!
f.setValue(args[1].data(using: .ascii), forKey: "inputMessage")
f.setValue("L", forKey: "inputCorrectionLevel")
let img = f.outputImage!.transformed(by: CGAffineTransform(scaleX: 1, y: 1))
let rep = NSBitmapImageRep(ciImage: img)
try! rep.representation(using: .png, properties: [:])!.write(to: URL(fileURLWithPath: args[2]))
'''


def qr_png(code, out_png):
    """edu.nl-style QR: modules edge to edge, 'edu.nl/<code>' label underneath (320 x 346 like theirs)."""
    from PIL import Image, ImageDraw, ImageFont
    url = f'https://edu.nl/{code}'
    with tempfile.TemporaryDirectory() as td:
        sw, raw = os.path.join(td, 'qr.swift'), os.path.join(td, 'raw.png')
        open(sw, 'w').write(QR_SWIFT)
        subprocess.run(['swift', sw, url, raw], check=True, capture_output=True)
        m = Image.open(raw).convert('L')
    # CoreImage adds a 1-module margin already; crop to the modules and re-add our own margin
    px = m.load(); W, H = m.size
    dark = [(i, j) for i in range(W) for j in range(H) if px[i, j] < 128]
    x0 = min(i for i, _ in dark); x1 = max(i for i, _ in dark)
    y0 = min(j for _, j in dark); y1 = max(j for _, j in dark)
    mods = m.crop((x0, y0, x1 + 1, y1 + 1))
    n = mods.size[0]
    side = 320
    cell = side // n            # edu.nl's own PNG runs (nearly) edge to edge
    qr = mods.resize((n * cell, n * cell), Image.NEAREST)
    canvas = Image.new('RGB', (side, 346), 'white')
    off = (side - n * cell) // 2
    canvas.paste(qr.convert('RGB'), (off, off))
    d = ImageDraw.Draw(canvas)
    font = ImageFont.truetype('/System/Library/Fonts/Supplemental/PTSans.ttc', 22)
    label = f'edu.nl/{code}'
    tw = d.textlength(label, font=font)
    d.text(((side - tw) / 2, off + n * cell + 2), label, fill='black', font=font)
    canvas.save(out_png)
    return url


def swap_qr(code, png=None):
    """Replace the QR picture on slides 2 and the last (one shared media part) and its alt text.
    With png, use that file (edu.nl's own download) instead of generating one."""
    assert re.fullmatch(r'[A-Za-z0-9_-]+', code), code
    url = f'https://edu.nl/{code}'
    if png is None:
        png = os.path.join(tempfile.mkdtemp(), 'qr.png')
        qr_png(code, png)
    prs = Presentation(OUT)
    hits = 0
    for idx, sl in enumerate(prs.slides, 1):
        for sh in sl.shapes:
            descr = sh._element.find('.//' + qn('p:cNvPr'))
            if descr is not None and 'qr-code for edu.nl/' in (descr.get('descr') or ''):
                blip = sh._element.find('.//' + qn('a:blip'))
                part = sl.part.related_part(blip.get(qn('r:embed')))
                part._blob = open(png, 'rb').read()
                descr.set('descr', f'qr-code for edu.nl/{code}')
                hits += 1
                print(f'slide {idx}: QR -> {url} ({part.partname})')
    assert hits == 2, hits
    prs.save(OUT)


if __name__ == '__main__':
    if sys.argv[1] == 'build':
        build('--questions' in sys.argv)
    elif sys.argv[1] == 'qr':
        swap_qr(sys.argv[2], sys.argv[3] if len(sys.argv) > 3 else None)
    elif sys.argv[1] == 'qrtest':
        print(qr_png(sys.argv[2], sys.argv[3]))
