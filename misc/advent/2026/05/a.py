import itertools as it


def parse(op: str):
    if op.isnumeric():
        return lambda n: int(str(n) + op)
    if op.startswith("*"):
        return lambda n: n * int(op[1:])
    if op.startswith("/"):
        return lambda n: n // int(op[1:])
    if "->" in op:
        a, b = op.split("->")
        return lambda n: int(str(n).replace(a, b))
    if op == "oct":
        return lambda n: int(oct(n)[2:])
    if op == "bksp":
        return lambda n: int(0 if not str(n)[:-1] else int(str(n)[:-1]))
    raise Exception(f"failure: {op}")


def runall(inp: str) -> int:
    ops = [parse(x.strip("[]")) for x in inp.strip().split(" ")]
    poss = (
        {a(0) for a in ops}
        | {b(a(0)) for a, b in it.product(ops, ops)}
        | {c(b(a(0))) for a, b, c in it.product(ops, ops, ops)}
    )
    return sum(poss)


print(runall(open("input.txt").read()))

tests = [(4268, "[9] [*9] [/2] [1->9] [oct] [bksp]")]
for exp, t in tests:
    val = runall(t)
    assert val == exp, f"{exp} != {val} == runall({t})"
