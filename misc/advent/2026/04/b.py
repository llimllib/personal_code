import math


def mat(pre: str, s: str) -> bool:
    for i, c in enumerate(pre):
        val = "" if c == "?" else c
        for j in range(1, math.floor(len(s) / len(pre))):
            cc = s[i + j * len(pre)]
            if not val and cc != "?":
                val = cc
                continue
            if cc != val and cc != "?":
                return False
    return True


def pr(s: str) -> int:
    """return the minimum prefix length that generates s"""
    for i, _ in enumerate(s):
        if mat(s[: i + 1], s):
            return i + 1
    assert s == "", s


print(pr("".join(l.strip() for l in open("input.txt"))))

tests = [
    (3, "rgbrgbrgbr"),
    (2, "?rv"),
    (5, "o??v???y"),
    (4, "??bg?v??"),
    (1, "??b?????"),
    (1, "???"),
    (2, "??by??"),
    (16, "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"),
]
for exp, t in tests:
    assert exp == pr(t), f"{exp} != {pr(t)} == pr({t})"
