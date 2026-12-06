import sys
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "05"


def parse_line(line):
    return line


def microwave(display, button, limit=0):
    puzzle = "[6] [bksp] [*8] [9] [1->9] [0->4] [/3] [*9] [oct]"
    result = 0
    match button:
        case 0:
            result = display * 10 + 6
        case 1:
            result = display // 10
        case 2:
            result = display * 8
        case 3:
            result = display * 10 + 9
        case 4:
            d = str(display)
            d = d.replace('1', '9')
            result = int(d)
        case 5:
            d = str(display)
            d = d.replace('0', '4')
            result = int(d)
        case 6:
            result = display // 3
        case 7:
            result = display * 9
        case 8:
            result = int(f"{display:o}")
    if limit:
        if result < 10 ** limit:
            return result
        else:
            return display
    return result


def solver(depth=0, limit=4):
    seen = {0}
    frontier = seen.copy()
    iteration = 0
    while (depth == 0 or iteration < depth) and frontier:
        current = set()
        iteration += 1
        for n in frontier:
            for b in range(9):
                r = microwave(n, b, limit)
                current.add(r)
        current.difference_update(seen)
        seen.update(current)
        frontier = current
    return sum(seen)


def main(input_dir=Path(sys.argv[1])):
    puzzle = "[6] [bksp] [*8] [9] [1->9] [0->4] [/3] [*9] [oct]"
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
        p1 = solver(depth=3, limit=0)
        p2 = solver(depth=0, limit=4)
        print_day(DAY, p1, p2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
