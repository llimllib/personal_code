def parse(map: str) -> tuple[str, int, int]:
    w, h = map.index("\n"), len([_ for _ in map.split("\n") if _])
    return (map.strip().replace("\n", ""), w, h)


def sqs(map: str, w: int, h: int) -> int:
    n = 0
    for x in range(w):
        for y in range(h):
            if map[h * y + x] != "#":
                continue
            # conduct a down-right search from this location for squares
            for δ in range(1, min(w - x, h - y)):
                if (
                    map[h * (y + δ) + (x + δ)] == "#"
                    and map[h * y + (x + δ)] == "#"
                    and map[h * (y + δ) + x] == "#"
                ):
                    # print(x, y, δ)
                    n += 1
    return n


print(sqs(*parse(open("input.txt").read())))


def rsqs(map: str, w: int, h: int) -> int:
    n = 0
    for x in range(w):
        for y in range(h):
            if map[h * y + x] != "#":
                continue
            for δx in range(1, (w - x) + 1):
                for δy in range((h - y) + 1):
                    if (
                        δx + δy > 0
                        and 0 <= (y + δx) < h
                        and 0 <= (x - δy) < w
                        and 0 <= (x + δx) < w
                        and 0 <= (y + δy) < h
                        and 0 <= (x + δx - δy) < w
                        and 0 <= (y + δx + δy) < h
                        and map[h * (y + δy) + (x + δx)] == "#"
                        and map[h * (y + δx) + (x - δy)] == "#"
                        and map[h * (y + δx + δy) + (x + δx - δy)] == "#"
                    ):
                        # print(x, y, δx, δy)
                        n += 1
    return n


print(rsqs(*parse(open("input.txt").read())))

# fmt: off
tests = [(1, """#...#
.....
.....
.....
#...#""",),
    (1, """#.###
.##.#
##.##
.#.#.
.##.#""",),
    (2, """.##..
.##.#
.....
#.##.
..##.""",),
    (5, """#.#.#
.....
#.#.#
.....
#.#.#""",),
    ( 30, """#####
#####
#####
#####
#####""",),
]
# fmt: on

for exp, m in tests:
    assert exp == sqs(*parse(m)), f"expected {exp} got {sqs(*parse(m))}\n{m}"

# fmt: off
tests = [(1, """#...#
.....
.....
.....
#...#""",),
    (1, """.#...
....#
.....
#....
...#.""",),
    (1, """..#..
.....
#...#
.....
..#..""",),
    (1, """....#..
.......
#......
.......
......#
.......
..#....""",),
    (6, """#..#..#
.......
.......
#..#..#
.......
.......
#..#..#""",),
    (6, """..#....
....#..
.#....#
...#...
#....#.
..#....
....#..""",),
    (5, """#.###
.##.#
##.##
.#.#.
.##.#""",),
    (196, """#######
#######
#######
#######
#######
#######
#######""",),
]
# fmt: on

for exp, m in tests:
    assert exp == rsqs(*parse(m)), f"expected {exp} got {rsqs(*parse(m))}\n{m}"
