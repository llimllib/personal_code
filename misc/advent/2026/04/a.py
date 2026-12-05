from itertools import product


def gen(pre: str, s: str) -> bool:
    """return true if prefix generates s"""
    for i, c in enumerate(s):
        if c != "?" and c != pre[i % len(pre)]:
            return False
    return True


def mat(pre: str, s: str) -> bool:
    """replace every question mark in pre with every possibility, and return
    true if any of them match the string"""
    print(len(pre), pre)
    for comb in product(*["roygbv"] * pre.count("?")):
        p = pre
        for c in comb:
            p = p.replace("?", c, 1)
        if gen(p, s):
            return True
    return False


def pr(s: str) -> int:
    """return the minimum prefix length that generates s"""
    for i, _ in enumerate(s):
        if mat(s[: i + 1], s):
            return i + 1
    assert s == "", s


print(sum(pr(l.strip()) for l in open("input.txt")))

tests = [
    (3, "rgbrgbrgbr"),
    (2, "?rv"),
    (5, "o??v???y"),
    (4, "??bg?v??"),
    (1, "??b?????"),
    (1, "???"),
    (2, "??by??"),
]
for exp, t in tests:
    assert exp == pr(t), f"{exp} != {pr(t)} == pr({t})"
