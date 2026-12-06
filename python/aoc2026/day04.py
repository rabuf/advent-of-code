import sys
from itertools import cycle
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "04"


def validate_instructions(code: str, instructions: str):
    for c, g in zip(code, cycle(instructions)):
        if c != g and c != '?': return False
    return True


def gen_instruction_alt(code: str):
    minimum = len(set(code) - {'?'}) or 1
    maximum = len(code)
    for limit in range(minimum, maximum + 1):
        instruction_set = [None] * limit
        for i, c in enumerate(code):
            if c == '?': continue
            pos = i % limit
            if instruction_set[pos] is not None:
                if instruction_set[pos] != c:
                    break
                else:
                    continue
            instruction_set[pos] = c
        candidate = ''.join(c if c is not None else 'r' for c in instruction_set)
        if validate_instructions(code, candidate):
            return candidate
    return ''


def part1(barcodes):
    return sum(len(gen_instruction_alt(code)) for code in barcodes)


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(f.read().splitlines())
        p1 = part1(lines)
        p2 = len(gen_instruction_alt(''.join(lines)))
        print_day(DAY, p1, p2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
