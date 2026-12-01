from collections import Counter
from functools import reduce
from operator import mul

print(
    reduce(
        mul,
        [
            y
            for (y, _) in Counter(
                int(x.strip()) for x in open("input.txt")
            ).most_common(3)
        ],
    )
)

print(
    reduce(
        mul,
        [
            y
            for (y, _) in list(
                reversed(
                    Counter(int(x.strip()) for x in open("input.txt")).most_common()
                )
            )[:3]
        ],
    )
)
