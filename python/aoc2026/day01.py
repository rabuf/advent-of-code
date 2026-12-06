import sys
from collections import Counter
from functools import reduce
from operator import mul
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "01"


def parse_line(line):
    return int(line)


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
        ## Part 1
        c = Counter(lines)
        day1 = reduce(mul, (t for t, c in c.most_common(3)), 1)
        day2 = reduce(mul, (t for t, c in c.most_common()[-3:]), 1)
        print_day(DAY, day1, day2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
