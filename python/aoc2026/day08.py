import sys
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "08"


def parse_line(line):
    return line


def part1(seed, start, length):
    generated = seed
    n = 1
    while len(generated) < length + start:
        generated = generated + ''.join(reversed(generated[n - 1:n + n - 1]))
        n += 1
    return generated[start - 1:start + length - 1]


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
        seed = lines[0].split()[1]
        start = int(lines[1].split()[2])
        length = int(lines[2].split()[2])
        p1 = part1(seed, start, length)
        print_day(DAY, p1)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
