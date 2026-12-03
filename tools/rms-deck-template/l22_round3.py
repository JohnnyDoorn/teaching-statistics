"""L22 round 3 (Wed 2 Dec 2026, lecture Thu 3 Dec): his ANS screenshot under slide 75's bullet.

    python3 l22_round3.py <in.pptx> <out.pptx>

  ans     slide 75 ('Bayesian Item Bank on ANS', added by l22_itembank.py with a short text box so a screenshot
          fits under it). His screenshot (2 Dec) shows what students see: open question 75a in the 'Bayesian
          practice' assignment, with the course breadcrumb on top and the question list on the left. His
          alternative (the teacher-side bank listing, 'L22'/'L23' folders, '89 EXERCISES') stays out unless
          he asks. The picture keeps its aspect ratio, sits centred under the text box and stops above the
          slide number; no outline, like every other picture in the deck.
"""
import hashlib, os, re, sys
from l18_round1 import L18Deck

EMU = 914400
FIG = os.path.expanduser('~/surfdrive/Teaching/RMS/FiguresLectures/l22_ans_bayes_practice.png')
SHA_ROUND2 = 'd5575c7d9976b868'          # live deck after l22_round2.py (30 Nov)
PX = (1582, 570)                         # FIG's size
TOP, BOTTOM = int(3.2 * EMU), int(6.85 * EMU)   # text box ends at 3.10 in, slide number starts at 6.95 in
SLIDE_W = 12192000
PIC = ('<p:pic><p:nvPicPr><p:cNvPr id="{id}" name="ANS Bayesian practice" descr="Screenshot of ANS: open question 75a '
       'of the Bayesian practice assignment in the RMS course, with the list of questions on the left"/><p:cNvPicPr>'
       '<a:picLocks noChangeAspect="1"/></p:cNvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed="{rid}"/>'
       '<a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr><a:xfrm><a:off x="{x}" y="{y}"/>'
       '<a:ext cx="{cx}" cy="{cy}"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:ln w="0"><a:noFill/>'
       '</a:ln></p:spPr></p:pic>')


def item_ans(d):
    n = 75
    s = d.get(d.sp(n))
    assert '<a:t>Bayesian Item Bank on ANS</a:t>' in s and '<p:pic>' not in s, 'slide 75 is not the empty item-bank slide'
    assert '<a:off x="838080" y="1825560"/><a:ext cx="10508040" cy="1005840"/>' in s   # l22_itembank's short box
    data = open(FIG, 'rb').read()
    w, h = int.from_bytes(data[16:20], 'big'), int.from_bytes(data[20:24], 'big')
    assert (w, h) == PX, (w, h)
    cy = BOTTOM - TOP
    cx = round(cy * w / h)
    x = (SLIDE_W - cx) // 2
    assert 838080 <= x and x + cx <= 838080 + 10508040, 'wider than the body column'
    rid = d.add_rel(n, d.add_media('l22_ans_bayes_practice.png', data))
    new_id = max(int(i) for i in re.findall(r'<p:cNvPr id="(\d+)"', s)) + 1
    pic = PIC.format(id=new_id, rid=rid, x=x, y=TOP, cx=cx, cy=cy)
    num = '<p:sp><p:nvSpPr><p:cNvPr id="4" name="Slide Number Placeholder"/>'
    assert s.count(num) == 1
    d.put(d.sp(n), s.replace(num, pic + num))     # z-order: above the text box, below the slide number
    print(f'  slide {n}: picture {cx / EMU:.2f} x {cy / EMU:.2f} in at ({x / EMU:.2f}, {TOP / EMU:.2f}), '
          f'{w / (cx / EMU):.0f} ppi')


ITEMS = {'ans': item_ans}

if __name__ == '__main__':
    src, out, *items = sys.argv[1:]
    sha = hashlib.sha256(open(src, 'rb').read()).hexdigest()
    assert sha.startswith(SHA_ROUND2), f'{src} changed since round 2 ({sha[:16]}); diff it before applying'
    d = L18Deck(src)
    for it in (items or list(ITEMS)):
        print(f'[{it}]')
        ITEMS[it](d)
    d.save(out)
