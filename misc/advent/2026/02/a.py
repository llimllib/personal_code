from itertools import pairwise

[r, o, y, g, b, v] = [0, 1, 2, 3, 4, 5]
colors = {s: eval(s) for s in list("roygbv")}


def d(s: str, c: str) -> int:
    """distance from s to c"""
    state, dest = colors[s], colors[c]
    if dest == state:
        return 6
    return dest - state if dest > state else 6 - state + dest


def sumd(s: str) -> int:
    """sum of distances in a string"""
    return sum(d(x, y) for x, y in pairwise("r" + s))


print(sumd("obbvb"))
print(sumd(open("input.txt").read().strip()))


def maxd(s: str) -> int:
    """max distance for an instruction list s"""
    s = "r" + s
    new, s = s[0], s[1:]
    for _ in s:
        m = max((d(new[-1], x), i) for i, x in enumerate(s))[1]
        new, s = new + s[m], s[:m] + s[m + 1 :]
    return sumd(new[1:])


print(maxd("rybryb"))
print(maxd("vrvbvg"))
print(maxd(open("input.txt").read().strip()))
