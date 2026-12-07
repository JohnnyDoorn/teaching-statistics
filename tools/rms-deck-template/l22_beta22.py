"""L22 version 2 (Thu 3 Dec 2026): Alex's prior Beta(2, 2) instead of the uniform Beta(1, 1).

    python3 l22_beta22.py <live deck> <out.pptx>
    python3 l22_beta22.py --fallback <out.pptx> <out.pdf>    # after a PowerPoint export of <out.pptx>

His ask (3 Dec, after the lecture): "make a second version of today's lecture (would like to maybe upload that
one), where the prior distribution is not uniform but rather a=b=2 or something like that (students often confuse
the uniform prior with the marginal likelihood bar in the figures so helps if they are not both flat".

The live deck is not changed. Figures: ~/surfdrive/Teaching/RMS/FiguresLectures/RMS_FiguresLecture22_beta22.R
writes l22_beta22/<media name>.png, one per picture the deck shows for Alex's model, and they replace those media
parts (each is checked to be used only on the slides listed). Numbers, Beta(10, 4) posterior after 8 heads in 10:
marginal likelihood 0.0944 (was 1/11 = 0.091), crossings 0.572 and 0.942 (were 0.568 and 0.943), median 0.725
(was 0.764), 95% central credible interval (0.46, 0.91) (was (0.48, 0.94)).

Slides 17-20 (the beta distribution in general, a = b = 1 as the uninformative starting point) stay as they are;
so do the hidden pictures under slide 47's and 63's plots (image28, image44) and every slide about Sarah, Paul or
David. --fallback crops slide 21's 'Beta(2, 2)' box from the export for the equation box's fallback picture
(image16), which viewers without Office math show.
"""
import hashlib, os, re, subprocess, sys, tempfile
from l16_round1 import L16Deck

LIVE_SHA = '5d271d1e50ff7f1e'            # live deck, his 11:57 save (3 Dec): round 4 + slide 72's no-calculation note
FIGS = os.path.expanduser('~/surfdrive/Teaching/RMS/FiguresLectures/l22_beta22')
MEDIA = {  # media part -> the slides that use it (all about Alex's model)
    'image15.png': {21, 22, 23, 32}, 'image34.png': {52, 53},
    'image29.png': {47, 49}, 'image30.png': {50}, 'image31.png': {51}, 'image33.png': {52},
    'image35.png': {53}, 'image36.png': {53}, 'image37.png': {53, 60, 61}, 'image38.png': {54, 55},
    'image42.png': {60}, 'image43.png': {62}, 'image45.png': {63, 64},
}
TEXT = [  # (slide, old, new, count)
    (21, '<a:t> Beta(1, 1)</a:t>', '<a:t> Beta(2, 2)</a:t>', 1),
    (47, 'the marginal likelihood equals 0.091', 'the marginal likelihood equals 0.094', 1),
    (48, '0.091', '0.094', 2),
    (49, '(= 0.091)', '(= 0.094)', 1),
    (50, '(= 0.091)', '(= 0.094)', 1),
    (51, '(= 0.091)', '(= 0.094)', 1),
    (60, 'a = 1 + 8', 'a = 2 + 8', 1),
    (60, 'b = 1 + 2', 'b = 2 + 2', 1),
    (62, 'Median = 0.764', 'Median = 0.725', 1),
    (63, '(0.48, 0.94)', '(0.46, 0.91)', 1),
    (64, '(0.48, 0.94)', '(0.46, 0.91)', 1),
    (64, 'between 0.48 and 0.94', 'between 0.46 and 0.91', 1),
]
EMU = 914400


def users(d):
    """media name -> set of slide positions whose rels point at it (masters and layouts too, as 0)."""
    pos = {('ppt/' + f).split('/')[-1]: i + 1 for i, f in enumerate(d.slide_files())}
    out = {}
    for p, data in d.parts.items():
        if not p.endswith('.rels'):
            continue
        owner = p.split('/')[-1][:-5]
        for m in re.findall(r'Target="\.\./media/([^"]+)"', data.decode('utf-8')):
            out.setdefault(m, set()).add(pos.get(owner, 0) if '/slides/' in p else 0)
    return out


def png_size(data):
    return int.from_bytes(data[16:20], 'big'), int.from_bytes(data[20:24], 'big')


def build(src, out):
    sha = hashlib.sha256(open(src, 'rb').read()).hexdigest()
    assert sha.startswith(LIVE_SHA), f'{src} changed since his 11:57 save ({sha[:16]}); diff it before applying'
    d = L16Deck(src)
    u = users(d)
    for name, slides in MEDIA.items():
        assert u.get(name) == slides, (name, u.get(name), slides)
        old, new = d.parts['ppt/media/' + name], open(os.path.join(FIGS, name), 'rb').read()
        (ow, oh), (nw, nh) = png_size(old), png_size(new)
        d.put('ppt/media/' + name, new)
        print(f'  {name} ({", ".join(map(str, sorted(slides)))}): {ow}x{oh} -> {nw}x{nh}')
    for n, old, new, k in TEXT:
        d.rep(n, old, new, count=k)
        print(f'  slide {n}: {old!r} -> {new!r}' + (f' ({k}x)' if k > 1 else ''))
    d.save(out)


def fallback(deck, pdf):
    """Slide 21's fallback picture for the 'θ ∽ Beta(2, 2)' box, cropped from PowerPoint's own export."""
    d = L16Deck(deck)
    s = d.get(d.sp(21))
    fb = re.search(r'<mc:Fallback[^>]*>(.*?)</mc:Fallback>', s[s.find('Beta(2, 2)'):], re.S).group(1)
    rid = re.search(r'r:embed="(rId\d+)"', fb).group(1)
    x, y, cx, cy = (int(v) / EMU for v in re.search(
        r'<a:off x="(\d+)" y="(\d+)"/><a:ext cx="(\d+)" cy="(\d+)"', fb).groups())
    rels = d.get(d.rp(21))
    media = re.search(rf'Id="{rid}"[^>]*Target="\.\./media/([^"]+)"', rels) or \
        re.search(rf'Target="\.\./media/([^"]+)"[^>]*Id="{rid}"', rels)
    name = media.group(1)
    assert users(d)[name] == {21}, users(d)[name]
    hidden_before = sum(1 for k in range(1, 21) if re.search(r'<p:sld\b[^>]*show="0"', d.get(d.sp(k))))
    page = 21 - hidden_before
    ow, oh = png_size(d.parts['ppt/media/' + name])
    with tempfile.TemporaryDirectory() as t:
        dpi = 300
        subprocess.run(['pdftoppm', '-r', str(dpi), '-png', '-singlefile', '-f', str(page), '-l', str(page),
                        pdf, os.path.join(t, 'p')], check=True)
        from PIL import Image
        im = Image.open(os.path.join(t, 'p.png'))
        sw = 12192000 / EMU
        k = im.width / sw
        box = (round(x * k), round(y * k), round((x + cx) * k), round((y + cy) * k))
        crop = im.crop(box)
        crop.save(os.path.join(t, 'c.png'))
        data = open(os.path.join(t, 'c.png'), 'rb').read()
    d.put('ppt/media/' + name, data)
    print(f'  slide 21 fallback {name}: {ow}x{oh} -> {crop.width}x{crop.height} (page {page})')
    d.save(deck)


if __name__ == '__main__':
    if sys.argv[1] == '--fallback':
        fallback(sys.argv[2], sys.argv[3])
    else:
        build(sys.argv[1], sys.argv[2])
