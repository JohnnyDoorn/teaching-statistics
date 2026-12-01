#!/usr/bin/env python3
"""L22 (2026-11-27): one slide on the Bayesian item bank, right after the example exam question (slides 73-74).

    python3 l22_itembank.py <in.pptx> <out.pptx>

Johnny's ask (27 Nov): "make sure to include a slide in L22 mentioning the itembank, all old bayesian exam questions
from the past +-7 years"; then "maybe say past 10 years even ... maybe even just first bulletpoint is enough, and i'll put
a screenshot from Ans in there to fill it up". The bank: exams/rms/2026/bayes-bank/ (89 exercises, 99 questions, imported 27 Nov; every
question has a model answer, the open ones sit in a self-reviewed section with model answer and criteria).
New slide 75 sits after the highest L22 slide anything cites (68), so no cited number moves.
"""
import re
import sys

from l18_round1 import L18Deck
from l18_round2 import bullet_slide, insert_slide

TITLE = "Bayesian Item Bank on ANS"
PARAS = [("All old Bayesian exam questions from the past 10 years, almost 100 questions", 0)]
# one bullet, his call (27 Nov): he puts an ANS screenshot under it, so the text box only holds two lines
BOX = ('<a:ext cx="10508040" cy="4343760"/>', '<a:ext cx="10508040" cy="1005840"/>')


def text(d, n):
    return " ".join(re.findall(r"<a:t>([^<]*)</a:t>", d.get(d.sp(n))))


def main():
    src, out = sys.argv[1], sys.argv[2]
    d = L18Deck(src)
    n = len(d.slide_files())
    assert n == 77, n                                        # the 30 Oct deck
    assert text(d, 73).startswith("Example Exam Question") and text(d, 74).startswith("Example Exam Question")
    assert "Sneak peek" in text(d, 75)
    assert not any(TITLE in text(d, k) for k in range(1, n + 1)), "the slide is there already"
    xml = bullet_slide(TITLE, PARAS)
    assert xml.count(BOX[0]) == 1
    insert_slide(d, 74, xml.replace(*BOX))
    d.save(out)


if __name__ == "__main__":
    main()
