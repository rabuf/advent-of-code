import sys
from functools import partial
from operator import mul
from pathlib import Path

import networkx as nx

from aoc_util import print_day

YEAR = "2026"
DAY = "06"


def parse_line(line) -> (str, [str]):
    source, destinations = line.split("-")
    destinations = destinations.split(",")
    return source, destinations


def gen_candidates(p, distance):
    candidates = set()
    for d1 in range(distance + 1):
        d2 = distance - d1
        delta = d1 + d2 * 1j
        candidates.update((
            p + delta,
            p - delta,
            p + delta * 1j,
            p - delta * 1j,
            p + delta.conjugate(),
            p - delta.conjugate(),
            p + delta.conjugate() * 1j,
            p - delta.conjugate() * 1j,
        ))
    return candidates


def part3(graph):
    known = {'1': 47 + 30j, '2': 29 + 59j, '3': 56 + 35j}

    def unique_coord(u):
        candidates = gen_candidates(known['1'], nx.shortest_path_length(graph, '1', u))
        for k, coord in known.items():
            candidates &= gen_candidates(coord, nx.shortest_path_length(graph, k, u))
            if len(candidates) == 1:
                return candidates.pop()
        return None

    for n in set(graph.nodes()) - set(known.keys()):
        coord = unique_coord(n)
        if coord:
            known[n] = coord
            coord_2026 = unique_coord('2026')
            if coord_2026:
                return f"{int(coord_2026.real)},{int(coord_2026.imag)}"


def part2(graph, center):
    corners = [n for n in graph.nodes if len(list(graph.neighbors(n))) == 2]
    bl = corners[0]
    tr = max(corners, key=lambda x: nx.shortest_path_length(graph, x, bl))
    br, tl = tuple(set(corners) - {bl, tr})
    center_coord = 20 + 20j
    known = {
        bl: 0,
        tr: 40 + 40j,
        br: 40,
        tl: 40j,
    }
    for node in ['1', '2', '3', '2026']:
        candidates = gen_candidates(center_coord, nx.shortest_path_length(graph, center, node))
        for n, coord in known.items():
            candidates.intersection_update(gen_candidates(coord, nx.shortest_path_length(graph, n, node)))
            if len(candidates) == 1:
                break
            assert len(candidates) != 0
        assert len(candidates) == 1
        known[node] = candidates.pop()
    grid = {'1': 47 + 30j, '2': 29 + 59j, '3': 56 + 35j}
    rotate = partial(mul, 1j)
    for t in [
        lambda a: a,
        rotate,
        rotate,
        rotate,
        complex.conjugate,
        rotate,
        rotate,
        rotate,
    ]:
        known = {n: t(coord) for n, coord in known.items()}
        d1, d2, d3 = known['1'] - grid['1'], known['2'] - grid['2'], known['3'] - grid['3']
        if d1 == d2 and d1 == d3:
            coord = known['2026'] - d1
            return f"{int(coord.real)},{int(coord.imag)}"


def part1(graph):
    corners = [n for n in graph.nodes if len(list(graph.neighbors(n))) == 2]
    visited = {corners[0]}

    def walk(a, b, depth):
        visited.update([a, b])
        an = set(graph.neighbors(a))
        bn = set(graph.neighbors(b))
        c = (an.intersection(bn) - visited).pop()
        if depth == 20:
            return c
        visited.add(c)
        ca, cb = tuple(set(graph.neighbors(c)) - visited)
        return walk(ca, cb, depth + 1)

    a, b = tuple(graph.neighbors(corners[0]))
    return walk(a, b, 1)


def main(input_dir=Path(sys.argv[1])):
    try:
        with open(input_dir / YEAR / f"{DAY}.txt") as f:
            lines = list(map(parse_line, f.read().splitlines()))
        g = nx.Graph()
        for source, destinations in lines:
            g.add_edges_from((source, d) for d in destinations)
        p1 = part1(g)
        p2 = part2(g, p1)
        print_day(DAY, p1, p2)
    except IOError as e:
        print(e)


if __name__ == "__main__":
    main()
