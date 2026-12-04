def parse(map: str) -> tuple[list[str], int, int]:
    w, h = map.index("\n"), len([_ for _ in map.split("\n") if _])
    return (map.strip().replace("\n", ""), w, h)


def sqs(map: list[str], w: int, h: int) -> int:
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


def rsqs(map: list[str], w: int, h: int) -> int:
    n = 0
    for x in range(w):
        for y in range(h):
            if map[h * y + x] != "#":
                continue
            # conduct a down-right search from this location for squares
            for δx in range(x, w):
                for δy in range(y, h):
                    if (
                        map[h * (y + δy) + (x + δx)] == "#"
                        and map[h * (y - δx) + (x - δy)] == "#"
                        and map[h * (y + δx) + (x - δx)] == "#"
                    ):
                        # print(x, y, δ)
                        n += 1
    return n


tests = [
    (
        1,
        """#...#
.....
.....
.....
#...#""",
    ),
    (
        1,
        """#.###
.##.#
##.##
.#.#.
.##.#""",
    ),
    (
        2,
        """.##..
.##.#
.....
#.##.
..##.""",
    ),
    (
        5,
        """#.#.#
.....
#.#.#
.....
#.#.#""",
    ),
    (
        30,
        """#####
#####
#####
#####
#####""",
    ),
]

for exp, m in tests:
    assert exp == sqs(*parse(m))

tests = [
    (
        1,
        """#...#
.....
.....
.....
#...#""",
    ),
    (
        1,
        """.#...
....#
.....
#....
...#.""",
    ),
    (
        1,
        """..#..
.....
#...#
.....
..#..""",
    ),
    (
        1,
        """....#..
.......
#......
.......
......#
.......
..#....""",
    ),
    (
        6,
        """#..#..#
.......
.......
#..#..#
.......
.......
#..#..#""",
    ),
    (
        6,
        """..#....
....#..
.#....#
...#...
#....#.
..#....
....#..""",
    ),
    (
        5,
        """#.###
.##.#
##.##
.#.#.
.##.#""",
    ),
    (
        196,
        """#######
#######
#######
#######
#######
#######
#######""",
    ),
]

for exp, m in tests:
    print(exp, m, rsqs(*parse(m)))
    assert exp == rsqs(*parse(m))
