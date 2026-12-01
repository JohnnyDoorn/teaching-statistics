"""L22 round 2 (Mon 30 Nov 2026, lecture Thu 3 Dec): the three things round 1 left alone. His word on 30 Nov:
"if those three things are better fixed then go for it". Run one item at a time or all at once:

    python3 l22_round2.py <in.pptx> <out.pptx> [<item> ...]

  quote   slide 9: the text box is the deck's only bare placeholder (<p:ph/>, so idx 0), and it took the
          title's style: Cantarell, whose opening quote looks like a closing one, at title size, with a tiny
          sub-bullet. It now points at the layout's body placeholder (type="body" idx="1"), like the content
          placeholders in L12 and L24, so it gets PT Sans at the body sizes, as on the deck's other bullet
          slides. The 2025 original set these runs in Cantarell by hand; the Sept 2026 font swap made PT Sans
          the body font, and this slide escaped it because the stripped override left the title style.
  theta   slide 20: 'θ∽ Beta(1, 1)' gets the plain space run that its twin 'θ ∽ Beta(3, 1)' has between the θ
          and the ∽ equation zone. The box's fallback picture (for apps without equation support) keeps the
          old spacing; PowerPoint and its PDF export draw the equation zone.
  alex    slides 31, 63 and hidden 67: 'Alex’' -> 'Alex’s', as the booklet writes it. The plot titles
          ('Alex' Model', 'Davids Model', 'Sarahs Model', 'Pauls Model') are pictures and stay.
"""
import sys
from l16_round1 import L16Deck


def item_quote(d):
    d.rep(9, '<p:nvPr><p:ph/></p:nvPr>', '<p:nvPr><p:ph type="body" idx="1"/></p:nvPr>')
    print('  slide 9: content placeholder -> body (idx 1)')


def item_theta(d):
    space = ('<a:r><a:rPr lang="en-US" sz="2200" b="0" strike="noStrike" spc="-1" dirty="0"><a:solidFill>'
             '<a:srgbClr val="000000"/></a:solidFill></a:rPr><a:t> </a:t></a:r>')
    s = d.get(d.sp(20))
    assert s.count('<a:t>θ</a:t></a:r>' + space + '<a14:m>') == 1      # the Beta(3, 1) twin
    d.rep(20, '<a:t>θ</a:t></a:r><a14:m>', '<a:t>θ</a:t></a:r>' + space + '<a14:m>')
    print('  slide 20: space between θ and ∽ (Beta(1, 1) box)')


def item_alex(d):
    d.rep(31, '<a:t>For now, we focus on Alex’ model</a:t>', '<a:t>For now, we focus on Alex’s model</a:t>')
    d.rep(63, '<a:t>Under Alex’ model, there is', '<a:t>Under Alex’s model, there is')
    d.rep(67, '(like Alex’, Sarah’s, Paul’s)', '(like Alex’s, Sarah’s, Paul’s)')
    print('  slides 31, 63, 67 (hidden)')


ITEMS = {'quote': item_quote, 'theta': item_theta, 'alex': item_alex}

if __name__ == '__main__':
    src, out, *items = sys.argv[1:]
    d = L16Deck(src)
    for it in (items or list(ITEMS)):
        print(f'[{it}]')
        ITEMS[it](d)
    d.save(out)
