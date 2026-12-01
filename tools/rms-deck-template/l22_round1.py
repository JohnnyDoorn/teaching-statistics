"""L22 pre-teaching round (lecture Thu 3 Dec 2026). The check ran on 28 Nov (deck untouched, sha256 bb0c3e9d...);
his go on 30 Nov: "Apply all", i.e. sections 1, 3, 4 and 5 of .claude/review/l22-round/findings.md, plus
slide 21 'On Tuesday' and slide 72's assignment sentence. Run one item at a time or all at once:

    python3 l22_round1.py <in.pptx> <out.pptx> <item> [<item> ...]

Content (his go 30 Nov):
  content   56: the Beta(30, 100) prior's posterior is Beta(38, 102), mean 0.27, so it stays at values < 0.5
            (the slide said > 0.5); 'A = 30' -> 'a = 30'. 62-63: the central 95% interval of Beta(9, 3) is
            [0.482, 0.940] (the booklet says so too), so (0.49, 0.94) -> (0.48, 0.94), three times.
            53: the lines are on slides 49/50, not 48/49.
  dates     21: L23 is Tuesday 8 Dec. 72: WA14 (this week) already has two Bayes items and WA15 gets the rest.
Links:
  links     71: binomial test / t-test / correlation pointed at MP4s that went in the 25 Aug jasp-gifs cleanup
            (404); the words stay, the links and their rels go ('Question 6.4 in book' links the booklet).
            17: the maglit.me link led to the dead Iowa beta applet (the booklet dropped it 10 Nov); that line goes.
Mechanical:
  typo      2 'compute  test statistic', 10 'describe', 19 'be starting point', 20 'Davids', 21 'how they learn',
            33 + 46 'something how well', 33 'specific  value', 45 '(θ =0.5)', 52 two missing ')',
            59 'a  =' / 'b  =' double spaces, 9 the sub-bullet set in Arial (now the theme's PT Sans)
  fit       2 the 'We observe data' box wider (it spilled 'value') and the blue box taller and higher
            (rendercheck SPILL 0.25 in); 18 the title on one line, as on slide 20; 25, 26 the green box below
            the two-line title; 31 the bullets clear of the plot; 41, 43 the result boxes clear of the slide
            number; 49 the orange box below the axis labels; 59 the box wide enough for 'a = 1 + 8'

Left as they are: slide 9's opening quote (the text has U+201C; it is Cantarell's glyph), 20's 'θ∽' spacing
(inside an equation object), 40-43's formula picture (inside the slide, 13.28 of 13.33 in), 'Alex'' (optional,
not chosen), slide 71's 'Question 6 in WA15' (WA15's Summary Statistics item becomes Q6), slide 7's clipart.
"""
import re, sys
from l16_round1 import L16Deck
from l12_round1 import _geom, _set_geom

EMU = 914400


def _xfrm(d, n, name, tag='p:sp', dx=0.0, dy=0.0, x=None, y=None, cx=None, cy=None):
    s, blk = d.shape_block(n, name, tag)
    _, (x0, y0, cx0, cy0) = _geom(blk)
    x1 = x0 + dx if x is None else x
    y1 = y0 + dy if y is None else y
    cx1, cy1 = (cx0 if cx is None else cx), (cy0 if cy is None else cy)
    d.put(d.sp(n), s.replace(blk, _set_geom(blk, x1, y1, cx1, cy1), 1))
    print(f'  slide {n} {name}: {cx0:.2f} x {cy0:.2f} at ({x0:.2f}, {y0:.2f}) -> {cx1:.2f} x {cy1:.2f} at ({x1:.2f}, {y1:.2f})')


def _drop_rel(d, n, rid):
    s = d.get(d.sp(n))
    assert f'r:id="{rid}"' not in s, (n, rid)
    rels = d.get(d.rp(n))
    new = re.sub(rf'<Relationship [^>]*Id="{rid}"[^>]*/>', '', rels)
    assert new != rels, (n, rid)
    d.put(d.rp(n), new)


# ---------------------------------------------------------------------------------- content
def item_content(d):
    d.rep(56, '<a:t>A = 30, b = 100</a:t>', '<a:t>a = 30, b = 100</a:t>')
    d.rep(56, 'the posterior is still situated at values &gt; 0.5</a:t>', 'the posterior is still situated at values &lt; 0.5</a:t>')
    d.rep(62, '<a:t>95% Credible interval = (0.49, 0.94)</a:t>', '<a:t>95% Credible interval = (0.48, 0.94)</a:t>')
    d.rep(63, '<a:t>95% Credible interval = (0.49, 0.94)</a:t>', '<a:t>95% Credible interval = (0.48, 0.94)</a:t>')
    d.rep(63, 'the true proportion is between 0.49 and 0.94</a:t>', 'the true proportion is between 0.48 and 0.94</a:t>')
    d.rep(53, '<a:t>Same lines as on slide 48/49!', '<a:t>Same lines as on slide 49/50!')
    print('  slides 56 (2x), 62, 63 (2x), 53')


def item_dates(d):
    d.rep(21, '<a:t>On Thursday we discuss comparing these models to each other</a:t>',
          '<a:t>On Tuesday we discuss comparing these models to each other</a:t>')
    d.rep(72, '<a:t>Weekly assignment: next week will include Bayes</a:t>',
          '<a:t>This week’s and next week’s assignments include Bayes</a:t>')
    print('  slides 21, 72')


# ---------------------------------------------------------------------------------- links
def item_links(d):
    s = d.get(d.sp(71))
    for rid, word in (('rId5', 'binomial test'), ('rId6', 't-test'), ('rId7', 'correlation')):
        old = f'<a:rPr lang="en-US" sz="2000" spc="-1" dirty="0"><a:hlinkClick r:id="{rid}"/></a:rPr><a:t>{word}</a:t>'
        assert s.count(old) == 1, (rid, s.count(old))
        s = s.replace(old, f'<a:rPr lang="en-US" sz="2000" spc="-1" dirty="0"/><a:t>{word}</a:t>')
    d.put(d.sp(71), s)
    for rid in ('rId5', 'rId6', 'rId7'):
        _drop_rel(d, 71, rid)
    s = d.get(d.sp(17))
    paras = [m.group(0) for m in re.finditer(r'<a:p>(?:(?!</a:p>).)*?</a:p>', s, re.S) if 'maglit.me' in m.group(0)]
    assert len(paras) == 1
    d.put(d.sp(17), s.replace(paras[0], '', 1))
    _drop_rel(d, 17, 'rId3')
    print('  slide 71: three dead video links unlinked; slide 17: the maglit line removed')


# ---------------------------------------------------------------------------------- mechanical
def item_typo(d):
    d.rep(2, '<a:t>We observe data, compute  test statistic and corresponding p-value</a:t>',
          '<a:t>We observe data, compute the test statistic and corresponding p-value</a:t>')
    d.rep(10, '<a:t> about a parameter value that describe a certain phenomenon</a:t>',
          '<a:t> about a parameter value that describes a certain phenomenon</a:t>')
    d.rep(19, 'there will always be starting point (e.g., a = b = 1)</a:t>', 'there will always be a starting point (e.g., a = b = 1)</a:t>')
    d.rep(20, 'so Davids model only postulates values', "so David’s model only postulates values")
    d.rep(21, '<a:t>Now we focus on a single model, and how they learn from data</a:t>',
          '<a:t>Now we focus on a single model, and how it learns from data</a:t>')
    d.rep(33, '<a:t>This tells us something how well </a:t>', '<a:t>This tells us something about how well </a:t>')
    d.rep(33, 'for this specific  value)</a:t>', 'for this specific value)</a:t>')
    d.rep(46, '<a:t>This tells us something how well </a:t>', '<a:t>This tells us something about how well </a:t>')
    d.rep(45, '<a:t>This figure fixes θ (θ =0.5) and varies k</a:t>', '<a:t>This figure fixes θ (θ = 0.5) and varies k</a:t>')
    d.rep(52, '(i.e., their updating ratio &lt; 1</a:t>', '(i.e., their updating ratio &lt; 1)</a:t>')
    d.rep(52, '(i.e., their updating ratio &gt;1</a:t>', '(i.e., their updating ratio &gt; 1)</a:t>')
    d.rep(59, '<a:t>This is a beta distribution with a  = 1 + 8</a:t>', '<a:t>This is a beta distribution with a = 1 + 8</a:t>')
    d.rep(59, '<a:t>b  = 1 + 2</a:t>', '<a:t>b = 1 + 2</a:t>')
    d.rep(9, '<a:r><a:rPr lang="en-NL" dirty="0"/><a:t>Not based on studying',
          '<a:r><a:rPr lang="en-NL" dirty="0"><a:latin typeface="+mn-lt"/></a:rPr><a:t>Not based on studying')
    print('  slides 2, 9, 10, 19, 20, 21, 33 (2x), 45, 46, 52 (2x), 59 (2x)')


def item_fit(d):
    # 2: the 'We observe data' box (in Group 803, whose child space maps 1:1) 3.25 -> 4.20 in wide
    s = d.get(d.sp(2))
    grp_old = ('<a:xfrm><a:off x="3087720" y="1463040"/><a:ext cx="4493160" cy="1050480"/>'
               '<a:chOff x="3087720" y="1463040"/><a:chExt cx="4493160" cy="1050480"/></a:xfrm>')
    assert s.count(grp_old) == 1
    grp_new = grp_old.replace('cx="4493160"', 'cx="5361840"')       # + 0.95 in, twice (ext and chExt)
    d.put(d.sp(2), s.replace(grp_old, grp_new, 1))
    _xfrm(d, 2, 'CustomShape 36', cx=4.20)
    _xfrm(d, 2, 'CustomShape 49', y=6.12, cy=1.18)                      # bottom 7.27 -> 7.30, holds both bullets
    # 18: the title gets slide 20's box, which keeps this title on one line
    d.rep(18, '<p:nvPr><p:ph type="title"/></p:nvPr></p:nvSpPr><p:spPr/>',
          '<p:nvPr><p:ph type="title"/></p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="548640" y="10080"/>'
          '<a:ext cx="10968480" cy="1140840"/></a:xfrm></p:spPr>')
    print('  slide 18 title: slide 20 geometry (0.60, 0.01), 12.00 x 1.25')
    # 18: with the title up, the plots and the three boxes move up 0.30 in, so the orange box clears the slide number
    _xfrm(d, 18, 'Picture 521', 'p:pic', dy=-0.30)
    for name in ('CustomShape 14', 'CustomShape 16', 'CustomShape 17'):
        _xfrm(d, 18, name, dy=-0.30)
    # 25, 26: the green box below the two-line title
    _xfrm(d, 25, 'CustomShape 3', dy=0.26)
    _xfrm(d, 26, 'CustomShape 3', dy=0.26)
    # 31: bullets end before the plot (which starts at 9.58 in)
    _xfrm(d, 31, 'CustomShape 3', cx=9.00)
    # 41, 43: result pictures left, clear of the slide number
    _xfrm(d, 41, 'Picture 678', 'p:pic', dx=-0.60)
    _xfrm(d, 43, 'Picture 692', 'p:pic', x=6.16, y=6.50, cx=6.04, cy=0.50)   # slide 41's size and place (same aspect)
    # 49: orange box below the axis labels
    _xfrm(d, 49, 'CustomShape 63', dy=0.15)
    # 59: wide enough for 'This is a beta distribution with a = 1 + 8' on one line
    _xfrm(d, 59, 'CustomShape 2', x=7.00, cx=5.40)


ITEMS = {'content': item_content, 'dates': item_dates, 'links': item_links, 'typo': item_typo, 'fit': item_fit}

if __name__ == '__main__':
    src, out, *items = sys.argv[1:]
    d = L16Deck(src)
    for it in (items or list(ITEMS)):
        print(f'[{it}]')
        ITEMS[it](d)
    d.save(out)
