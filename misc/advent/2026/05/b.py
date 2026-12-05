import itertools as it


def parse(op: str):
    if op.isnumeric():
        return lambda n: n if len(str(n)) == 4 else int(str(n) + op)
    if op.startswith("*"):
        return lambda n: n if n * int(op[1:]) > 9999 else n * int(op[1:])
    if op.startswith("/"):
        return lambda n: n // int(op[1:])
    if "->" in op:
        a, b = op.split("->")
        return lambda n: int(str(n).replace(a, b))
    if op == "oct":
        return lambda n: n if len(oct(n)) > 6 else int(oct(n)[2:])
    if op == "bksp":
        return lambda n: int(0 if not str(n)[:-1] else int(str(n)[:-1]))
    raise Exception(f"failure: {op}")


def runall(inp: str) -> int:
    ops = [parse(x.strip("[]")) for x in inp.strip().split(" ")]
    found = {0}
    while 1:
        frontier = set()
        for n in found:
            frontier |= {op(n) for op in ops}
        if not frontier - found:
            return sum(found)
        found |= frontier


print(runall(open("input.txt").read()))

tests = [(35332647, "[9] [*9] [/2] [1->9] [oct] [bksp]")]
for exp, t in tests:
    val = runall(t)
    assert val == exp, f"{exp} != {val} == runall({t})"
