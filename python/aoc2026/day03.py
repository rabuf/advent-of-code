import sys
from itertools import combinations
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "03"


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            trees = set()
            for row, line in enumerate(f.readlines()):
                for col, c in enumerate(line.strip()):
                    if c == "#":
                        trees.add(row + col * 1j)
        comp_sort_key = lambda x: (x.real, x.imag)
        squares = set()
        for p1, p2 in combinations(trees, 2):
            if p1.real == p2.real:
                d = p1 - p2
                p3 = p1 - d * 1j
                p4 = p2 - d * 1j
                if p3 in trees and p4 in trees:
                    squares.add(tuple(sorted([p1, p2, p3, p4], key=comp_sort_key)))
        part1 = len(squares)
        squares = set()
        for p1, p2 in combinations(trees, 2):
            d = p1 - p2
            p3 = p1 - d * 1j
            p4 = p2 - d * 1j
            if p3 in trees and p4 in trees:
                squares.add(tuple(sorted([p1, p2, p3, p4], key=comp_sort_key)))
        part2 = len(squares)
        print_day(DAY, part1, part2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
