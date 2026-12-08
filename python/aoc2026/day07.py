import sys
from collections import defaultdict
from pathlib import Path

import networkx as nx
import z3
from z3 import sat, Real

from aoc_util import print_day

YEAR = "2026"
DAY = "07"


def parse_line(line):
    return line.split()


def part2(lines):
    s = z3.Solver()
    vars = {}

    def make_vars(*names):
        result = []
        for n in names:
            if n in vars:
                result.append(vars[n])
                continue
            nx = Real('x' + n)
            ny = Real('y' + n)
            result.append((nx, ny))
            vars[n] = (nx, ny)
        return result

    for l in lines:
        match l:
            case x, 'is', 'at', c:
                cx, cy = tuple(map(int, c.split(',')))
                [(xx, xy)] = make_vars(x)
                s.add(xx == cx)
                s.add(xy == cy)
            case x, 'is', c, 'from', y:
                dx, dy = tuple(map(int, c.split(',')))
                [(xx, xy), (yx, yy)] = make_vars(x, y)
                s.add(xx == dx + yx)
                s.add(xy == dy + yy)
            case z, 'is', 'between', x, 'and', y:
                [(xx, xy), (yx, yy), (zx, zy)] = make_vars(x, y, z)
                s.add(zx == (xx + yx) / 2)
                s.add(zy == (xy + yy) / 2)
            case _:
                print(l)
    if s.check() == sat:
        m = s.model()
        x_var, y_var = vars['X']
        result = m[x_var], m[y_var]
        return result


def part1(lines):
    """
    This only solves part 1, part 2 will require more work. I have an idea for it but will probably just use z3a
    """
    coordinates = defaultdict(list)

    G = nx.Graph()

    def coord_fun(name, coord):
        def f():
            # print(f"{name}: {coord[0]},{coord[1]}")
            return coord

        return f

    def from_fun(name, coord, dx, dy):
        def f():
            x, y = coordinates[coord]()
            # print(f"{name}: {dx + x},{dy + y}")
            coordinates[name] = coord_fun(name, (x, y))
            return dx + x, dy + y

        return f

    def between_fun(name, x, y):
        def f():
            xx, xy = coordinates[x]()
            yx, yy = coordinates[y]()
            # print(f"{name}: {(xx + yx) // 2},{(xy + yy) // 2}")
            coordinates[name] = coord_fun(name, (xx + yx, xy + yy))
            return (xx + yx) // 2, (xy + yy) // 2

        return f

    for l in lines:
        match l:
            case x, 'is', 'at', c:
                coord = tuple(map(int, c.split(',')))
                coordinates[x] = coord_fun(x, coord)
            case x, 'is', c, 'from', y:
                dx, dy = tuple(map(int, c.split(',')))
                coordinates[x] = from_fun(x, y, dx, dy)
                G.add_edge(x, y)
            case z, 'is', 'between', x, 'and', y:
                coordinates[z] = between_fun(z, x, y)
                G.add_edge(z, x)
                G.add_edge(z, y)
            case _:
                print(l)
    return coordinates, G


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
        coordinates, G = part1(lines)
        p1 = coordinates['SHOVEL']()
        p2 = part2(lines)
        print_day(DAY, p1, p2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
