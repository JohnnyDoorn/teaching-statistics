"""L22 round 4 (Thu 3 Dec 2026, lecture day): one slide on p-values depending on the sampling intention.

    python3 l22_round4.py <in.pptx> <out.pptx>

His ask (3 Dec): "add a slide to today that illustrates the point about p-values being weird for depending on
intention with which data are gathered, showing how same data give different p-values; can be in one slide and
should include the quote about 'seems like a remarkable procedure' its also in the booklet".

Source: booklet ch1 (~/GitHubStuff/IntroductionBayesianInference/01-intro.qmd, lines 13-17), Lindley's version of
the tea test: Dr. Bristol judges six pairs of cups, outcome RRRRRW; "test six cups" gives p = 0.109 (binomial,
7/64), "test until her first mistake" gives p = 0.031 (0.5^5); Jeffreys (1961, p. 385) quote as the booklet gives it.
The verdict lines (alpha = 0.05) and the box colours follow slide 2 (green = p < alpha, pink = p > alpha).

Placement: right after slide 2 ('What Are We Doing?', the p-value critique). The practice bank and WA feedback
cite L22 slides 10-72, so the hidden full-screen photo (slide 4) moves to the end of the deck and slides 5-76 keep
their numbers.
"""
import re, sys, uuid
from xml.sax.saxutils import escape
from l16_round1 import L16Deck
from l18_round2 import insert_slide, NS

EMU = 914400
TITLE = 'Same Data, Different p-Values'
BULLETS = ['Dr. Bristol judges six pairs of cups (which had the tea poured first?)',
           'She is right for the first five pairs and wrong for the last (RRRRRW)',
           'The p-value depends on the intention with which the data were collected']
PLANS = [  # (fill, line, heading, lead-in, sequences, p, verdict): slide 2's pink (p > alpha) and green (p < alpha)
    ('FFA6A6', 'accent3', 'Test six cups, no more, no less', 'The only more extreme outcome is', 'RRRRRR',
     'p = 0.109', 'Not significant (α = 0.05)'),
    ('72BF44', 'accent4', 'Test until her first mistake', 'More extreme outcomes include', 'RRRRRRW, RRRRRRRW, …',
     'p = 0.031', 'Significant (α = 0.05)'),
]
QUOTE = ('“What the use of p implies, therefore, is that a hypothesis that may be true may be rejected because it '
         'has not predicted observable results that have not occurred. This seems a remarkable procedure.”')
WHO = 'Harold Jeffreys (1961, p. 385)'
STYLE = ('<p:style><a:lnRef idx="0"><a:scrgbClr r="0" g="0" b="0"/></a:lnRef><a:fillRef idx="0"><a:scrgbClr r="0" g="0" '
         'b="0"/></a:fillRef><a:effectRef idx="0"><a:scrgbClr r="0" g="0" b="0"/></a:effectRef><a:fontRef idx="minor"/>'
         '</p:style>')


def E(inch):
    return int(round(inch * EMU))


def _rpr(sz, tag='a:rPr'):
    return (f'<{tag} lang="en-US" sz="{sz}" b="0" strike="noStrike" spc="-1"><a:solidFill><a:srgbClr val="000000"/>'
            f'</a:solidFill></{tag}>')


def para(text, sz, algn='l', bullet=False, before=0):
    ppr = (f'<a:pPr marL="228600" indent="-223200"><a:lnSpc><a:spcPct val="90000"/></a:lnSpc><a:spcBef><a:spcPts '
           f'val="{before}"/></a:spcBef><a:buClr><a:srgbClr val="000000"/></a:buClr><a:buFont typeface="Arial"/>'
           f'<a:buChar char="&#8226;"/></a:pPr>') if bullet else (
           f'<a:pPr algn="{algn}"><a:lnSpc><a:spcPct val="100000"/></a:lnSpc><a:spcBef><a:spcPts val="{before}"/>'
           f'</a:spcBef><a:buNone/></a:pPr>')
    return f'<a:p>{ppr}<a:r>{_rpr(sz)}<a:t>{escape(text)}</a:t></a:r>{_rpr(sz, "a:endParaRPr")}</a:p>'


def box(id_, name, x, y, cx, cy, paras, fill=None, line=None, anchor='t'):
    sp = (f'<a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="{fill}"><a:alpha val="19000"/>'
          f'</a:srgbClr></a:solidFill><a:ln w="25560"><a:solidFill><a:schemeClr val="{line}"/></a:solidFill><a:round/>'
          '</a:ln>') if fill else ('<a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:noFill/><a:ln w="0"><a:noFill/>'
                                   '</a:ln>')
    return (f'<p:sp><p:nvSpPr><p:cNvPr id="{id_}" name="{name}"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>'
            f'<a:off x="{E(x)}" y="{E(y)}"/><a:ext cx="{E(cx)}" cy="{E(cy)}"/></a:xfrm>{sp}</p:spPr>{STYLE}'
            f'<p:txBody><a:bodyPr lIns="90000" tIns="45000" rIns="90000" bIns="45000" anchor="{anchor}"><a:noAutofit/>'
            f'</a:bodyPr><a:lstStyle/>{"".join(paras)}</p:txBody></p:sp>')


def slide_xml():
    x0, w = 838080 / EMU, 10508040 / EMU          # the deck's body column (slide 75's text box)
    gap = 0.5
    bw = (w - gap) / 2
    shapes = [box(3, 'Setup', x0, 1.75, w, 1.4,
                  [para(t, 2200, bullet=True, before=0 if i == 0 else 1001) for i, t in enumerate(BULLETS)])]
    for i, (fill, line, head, lead, seq, p, verdict) in enumerate(PLANS):
        shapes.append(box(4 + i, f'Plan {i + 1}', x0 + i * (bw + gap), 3.25, bw, 1.9,
                          [para(head, 2000, 'ctr'), para(lead, 1600, 'ctr', before=300), para(seq, 2000, 'ctr'),
                           para(p, 2800, 'ctr', before=300), para(verdict, 1600, 'ctr')], fill, line))
    shapes.append(box(6, 'Jeffreys quote', x0, 5.3, w, 1.3, [para(QUOTE, 1800), para(WHO, 1400, 'r', before=300)]))
    fld = '{%s}' % str(uuid.uuid4()).upper()
    return (f'<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n<p:sld {NS}><p:cSld><p:spTree>'
            '<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr>'
            '<p:grpSpPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="0" cy="0"/><a:chOff x="0" y="0"/><a:chExt cx="0" cy="0"/>'
            '</a:xfrm></p:grpSpPr>'
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Title"/><p:cNvSpPr><a:spLocks noGrp="1"/></p:cNvSpPr>'
            '<p:nvPr><p:ph type="title"/></p:nvPr></p:nvSpPr><p:spPr/>'
            '<p:txBody><a:bodyPr lIns="90000" tIns="45000" rIns="90000" bIns="45000" anchor="ctr"><a:noAutofit/></a:bodyPr>'
            '<a:lstStyle/><a:p><a:pPr><a:lnSpc><a:spcPct val="90000"/></a:lnSpc><a:buNone/></a:pPr>'
            f'<a:r><a:rPr lang="en-US" b="0"><a:solidFill><a:srgbClr val="000000"/></a:solidFill></a:rPr><a:t>{escape(TITLE)}'
            '</a:t></a:r><a:endParaRPr lang="en-US" b="0"/></a:p></p:txBody></p:sp>'
            + ''.join(shapes) +
            '<p:sp><p:nvSpPr><p:cNvPr id="7" name="Slide Number Placeholder"/><p:cNvSpPr><a:spLocks noGrp="1"/></p:cNvSpPr>'
            '<p:nvPr><p:ph type="sldNum" sz="quarter" idx="12"/></p:nvPr></p:nvSpPr>'
            '<p:spPr><a:xfrm><a:off x="8610480" y="6356520"/><a:ext cx="2740320" cy="362160"/></a:xfrm>'
            '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom></p:spPr>'
            '<p:txBody><a:bodyPr lIns="90000" tIns="45000" rIns="90000" bIns="45000" anchor="ctr"><a:noAutofit/></a:bodyPr>'
            f'<a:lstStyle/><a:p><a:pPr algn="r"><a:buNone/></a:pPr><a:fld id="{fld}" type="slidenum">'
            '<a:rPr lang="en-US" sz="1200"><a:solidFill><a:srgbClr val="8B8B8B"/></a:solidFill><a:latin typeface="+mn-lt"/>'
            '</a:rPr><a:t>#</a:t></a:fld><a:endParaRPr lang="en-US" sz="1200"><a:solidFill><a:srgbClr val="8B8B8B"/>'
            '</a:solidFill></a:endParaRPr></a:p></p:txBody></p:sp>'
            '</p:spTree></p:cSld><p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sld>')


def text(d, n):
    return ' '.join(re.findall(r'<a:t>([^<]*)</a:t>', d.get(d.sp(n))))


def hidden(d, n):
    return bool(re.search(r'<p:sld\b[^>]*show="0"', d.get(d.sp(n))))


def main():
    src, out = sys.argv[1], sys.argv[2]
    d = L16Deck(src)
    n = len(d.slide_files())
    assert n == 76, n
    assert text(d, 2).startswith('What Are We Doing?'), text(d, 2)[:40]
    s4 = d.get(d.sp(4))
    assert hidden(d, 4) and s4.count('<p:pic>') == 1 and not text(d, 4).strip(), 'slide 4 is not the hidden photo'
    assert not any(TITLE in text(d, k) for k in range(1, n + 1)), 'the slide is there already'
    before = [text(d, k) for k in range(5, n + 1)]
    insert_slide(d, 2, slide_xml())
    # hidden photo (now slide 5) to the end, so slides 5-76 keep their numbers
    pres = d.get('ppt/presentation.xml')
    ids = re.findall(r'<p:sldId [^>]*/>', pres)
    photo = ids[4]
    pres = pres.replace(photo, '', 1)
    pres = pres.replace(ids[-1], ids[-1] + photo, 1)
    d.put('ppt/presentation.xml', pres)
    assert [text(d, k) for k in range(5, n + 1)] == before, 'slides 5-76 moved'
    assert hidden(d, n + 1) and text(d, 3).startswith(TITLE)
    print(f'  hidden photo moved from slide 4 to slide {n + 1}; slides 5-{n} keep their numbers')
    d.save(out)


def fix_ref(src, out):
    """His version (3 Dec, 10:27): he put the hidden photo back at 4 and the new slide at 5, so every slide from
    'The Next 3 Lectures' on moved up one. Slide 54's pointer to the marginal-likelihood lines follows them."""
    d = L16Deck(src)
    assert len(d.slide_files()) == 77 and text(d, 5).startswith(TITLE) and hidden(d, 4)
    assert text(d, 50).startswith('Estimating a Proportion: Predictive Updating Factor') and '(= 0.091)' in text(d, 51)
    d.rep(54, 'Same lines as on slide 49/50!', 'Same lines as on slide 50/51!')
    print('  slide 54: "slide 49/50" -> "slide 50/51"')
    d.save(out)


if __name__ == '__main__':
    if sys.argv[1] == '--fix-ref':
        fix_ref(sys.argv[2], sys.argv[3])
    else:
        main()
