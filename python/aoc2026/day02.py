import sys
from functools import cache
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "02"


def parse_line(line):
    return line


@cache
def distance_to_next(position, instruction):
    PATH = "roygbvroygbv"
    index = PATH.index(position)
    d = PATH.index(instruction, index + 1)
    return d - index


def main(input_dir=Path(sys.argv[1])):
    PATH = "roygbv" + "roygbv"
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
            instructions = lines[0]
        part1 = 0
        position = 'r'
        for c in instructions:
            part1 += distance_to_next(position, c)
            position = c
        part2 = 0
        position = 'r'
        instruction_list = list(instructions)
        while instruction_list:
            instruction_set = set(instruction_list)
            best = None
            best_d = 0
            for i in instruction_set:
                d = distance_to_next(position, i)
                if d > best_d:
                    best = i
                    best_d = d
            part2 += best_d
            position = best
            instruction_list.remove(best)

        print_day(DAY, part1, part2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
