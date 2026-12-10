import sys
from collections import defaultdict
from pathlib import Path

from aoc_util import print_day

YEAR = "2026"
DAY = "09"


def make_grid(lines):
    grid = defaultdict(lambda: '#')
    for row, line in enumerate(lines):
        for col, char in enumerate(line):
            grid[row + col*1j] = char
    return grid, len(lines), len(lines[0])


def print_grid(grid, rows, cols):
    for row in range(rows):
        for col in range(cols):
            print(grid[row + col * 1j], end='')
        print()


def score_grid(grid):
    """
    | takes 2 microseconds to print.
    - takes 3 microseconds to print.
    F takes 5 microseconds to print.
    7 takes 7 microseconds to print.
    L takes 11 microseconds to print.
    J takes 13 microseconds to print.
    """
    score = 0
    ranks = {'|': 2, '-': 3, 'F': 5, '7': 7, 'L': 11, 'J': 13}
    for coord, val in list(grid.items()):
        if val != '.' and val != '#':
            score += ranks[val] * (1 + int(coord.real) + 1000 * int(coord.imag))
    return score


def part1(grid):
    """
    Filling in the gaps:
    -: F.7, F.-, F.J; -.-, -.J, -.7, L
    |: | |, | J, | L; F |, F J, F L; 7 |, 7 J, 7 L
    F: #?#?, #?7?, #?|#, #?J#; -...; J...; L...
    J: ?#?#, ?#?L, ?#?|, ?#?F; -; F; 7
    """
    changed = True
    unknowns = set()
    while changed:
        changed = False
        for coord, val in list(grid.items()):
            if val == '.':
                neighbors = [grid[coord + d] for d in [-1, +1, -1j, +1j]]
                match neighbors:
                    ## Cases where pairing determines what can be present
                    # horizontal line
                    case [_, _, 'F', '-'] | [_, _, 'F', 'J'] | [_, _, 'F', '7']\
                        | [_, _, '-', '-'] | [_, _, '-', 'J'] | [_, _, '-', '7']\
                        | [_, _, 'L', '-'] | [_, _, 'L', 'J'] | [_, _, 'L', '7']:
                        grid[coord] = '-'
                        changed = True
                    # vertical line above must be |, F, 7; below |, J, L
                    case ['|', '|', _, _] | ['|', 'L', _, _] | ['|', 'J', _, _]\
                        | ['F', '|', _, _] | ['F', 'L', _, _] | ['F', 'J', _, _]\
                        | ['7', '|', _, _] | ['7', 'L', _, _] | ['7', 'J', _, _]:
                        grid[coord] = '|'
                        changed = True
                    # J: above must be |, F, 7; left must be F, -, L
                    case ['|', _, 'F', _] | ['|', _, '-', _] | ['|', _, 'L', _]\
                        | ['F', _, 'F', _] | ['F', _, '-', _] | ['F', _, 'L', _]\
                        | ['7', _, 'F', _] | ['7', _, '-', _] | ['7', _, 'L', _]:
                        grid[coord] = 'J'
                        changed = True
                    # L: above |, F, 7; right -, 7, J
                    case ['|', _, _, '-'] | ['|', _, _, '7'] | ['|', _, _, 'J']\
                        | ['F', _, _, '-'] | ['F', _, _, '7'] | ['F', _, _, 'J']\
                        | ['7', _, _, '-'] | ['7', _, _, '7'] | ['7', _, _, 'J']:
                        grid[coord] = 'L'
                        changed = True
                    # F: below must be |, L, J; right must be -, 7, J
                    case [_, '|', _, '-'] | [_, '|', _, '7'] | [_, '|', _, 'J']\
                        | [_, 'L', _, '-'] | [_, 'L', _, '7'] | [_, 'L', _, 'J'] \
                        | [_, 'J', _, '-'] | [_, 'J', _, '7'] | [_, 'J', _, 'J']:
                        grid[coord] = 'F'
                        changed = True
                    # 7: below must be |, L, J; left must be -, F, L
                    case [_, '|', '-', _] | [_, '|', 'L', _] | [_, '|', 'F', _]\
                        | [_, 'L', '-', _] | [_, 'L', 'L', _] | [_, 'L', 'F', _]\
                        | [_, 'J', '-', _] | [_, 'J', 'L', _] | [_, 'J', 'F', _]:
                        grid[coord] = '7'
                        changed = True
                    ## Cases where _blocking_ determines what can be present
                    # F: up is #, -, J, L; left is #, J, |, 7
                    case ['#', _, '#', _] | ['#', _, 'J', _] | ['#', _, '|', _] | ['#', _, '7', _]\
                        | ['-', _, '#', _] | ['-', _, 'J', _] | ['-', _, '|', _] | ['-', _, '7', _]\
                        | ['J', _, '#', _] | ['J', _, 'J', _] | ['J', _, '|', _] | ['J', _, '7', _]\
                        | ['L', _, '#', _] | ['L', _, 'J', _] | ['L', _, '|', _] | ['L', _, '7', _]:
                        grid[coord] = 'F'
                        changed = True
                    # J: down is #, -, F, 7; right is #, L, |, F
                    case [_, '#', _, '#'] | [_, '#', _, 'L'] | [_, '#', _, '|'] | [_, '#', _, 'F']\
                        | [_, '-', _, '#'] | [_, '-', _, 'L'] | [_, '-', _, '|'] | [_, '-', _, 'F']\
                        | [_, '7', _, '#'] | [_, '7', _, 'L'] | [_, '7', _, '|'] | [_, '7', _, 'F']\
                        | [_, 'F', _, '#'] | [_, 'F', _, 'L'] | [_, 'F', _, '|'] | [_, 'F', _, 'F']:
                        grid[coord] = 'J'
                        changed = True
                    # L: down is #, 7, -, F; left is #, |, 7, J
                    case [_, '#', '#', _] | [_, '#', '|', _] | [_, '#', '7', _] | [_, '#', 'J', _]\
                        | [_, '7', '#', _] | [_, '7', '|', _] | [_, '7', '7', _] | [_, '7', 'J', _]\
                        | [_, '-', '#', _] | [_, '-', '|', _] | [_, '-', '7', _] | [_, '-', 'J', _]\
                        | [_, 'F', '#', _] | [_, 'F', '|', _] | [_, 'F', '7', _] | [_, 'F', 'J', _]:
                        grid[coord] = 'L'
                        changed = True
                    # 7: up is #, L, J, -; right is |, L, F, #
                    case ['#', _, _, '|'] | ['#', _, _, 'L'] | ['#', _, _, 'F'] | ['#', _, _, '#']\
                        | ['L', _, _, '|'] | ['L', _, _, 'L'] | ['L', _, _, 'F'] | ['L', _, _, '#']\
                        | ['J', _, _, '|'] | ['J', _, _, 'L'] | ['J', _, _, 'F'] | ['J', _, _, '#']\
                        | ['-', _, _, '|'] | ['-', _, _, 'L'] | ['-', _, _, 'F'] | ['-', _, _, '#']:
                        grid[coord] = '7'
                        changed = True
                    # |: left is 7, J, |, #; right is L, F, |, #
                    case [_, _, '7', 'L'] | [_, _, '7', 'F'] | [_, _, '7', '|'] | [_, _, '7', '#']\
                        | [_, _, 'J', 'L'] | [_, _, 'J', 'F'] | [_, _, 'J', '|'] | [_, _, 'J', '#']\
                        | [_, _, '|', 'L'] | [_, _, '|', 'F'] | [_, _, '|', '|'] | [_, _, '|', '#']\
                        | [_, _, '#', 'L'] | [_, _, '#', 'F'] | [_, _, '#', '|'] | [_, _, '#', '#']:
                        grid[coord] = '|'
                        changed = True
                    # -: up must be L, J, #, -; down must be 7, F, #, -
                    case ['L', '7', _, _] | ['L', 'F', _, _] | ['L', '#', _, _] | ['L', '-', _, _]\
                        | ['J', '7', _, _] | ['J', 'F', _, _] | ['J', '#', _, _] | ['J', '-', _, _]\
                        | ['#', '7', _, _] | ['#', 'F', _, _] | ['#', '#', _, _] | ['#', '-', _, _]\
                        | ['-', '7', _, _] | ['-', 'F', _, _] | ['-', '#', _, _] | ['-', '-', _, _]:
                        grid[coord] = '-'
                        changed = True
                    case u:
                        unknowns.add(tuple(u))
    for u in unknowns:
        pass
        # print("Unknown:")
        # print(f' {u[0]}\n{u[2]}.{u[3]}\n {u[1]}')
    # print(len(unknowns))


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = f.read().splitlines()
        grid, rows, cols = make_grid(lines)
        part1(grid)
        print_day(DAY, score_grid(grid), len(lines))
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
