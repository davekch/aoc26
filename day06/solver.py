#!/usr/bin/env python

from aoc import utils
from aoc.cli import main
from aoc.geometry import Vec
from collections import defaultdict, deque
from bidict import bidict


def parse(raw_data: str):
    g = defaultdict(set)
    for line in raw_data.splitlines():
        n, cs = line.split("-")
        node = int(n)
        connections = {int(c) for c in cs.split(",")}
        g[node] |= connections
        for c in connections:
            g[c].add(node)
    return g


def place_graph_on_grid(graph: dict) -> bidict:
    def is_corner(c):
        return len(graph[c]) == 2

    def is_edge(c):
        return len(graph[c]) == 3

    # get the corners of the grid (stricly unnecessary but this allows us to place
    # a corner at (0,0))
    corners = [n for n in graph if is_corner(n)]
    # chooose a corner to start with
    c = corners[0]
    e1, e2 = graph[c]
    coordinates = bidict({c: Vec(0,0), e1: Vec(1, 0), e2: Vec(0, 1)})
    queue = deque(c for c in graph[e1] | graph[e2] if c not in coordinates)
    while queue:
        c = queue.popleft()
        connections_in_grid = {coordinates[n] for n in graph[c] if n in coordinates}
        if len(connections_in_grid) == 4:
            coordinates[c] = Vec(
                sum(v.x for v in connections_in_grid) // 4,
                sum(v.y for v in connections_in_grid) // 4,
            )
        elif len(connections_in_grid) == 3:
            n1, n2, n3 = connections_in_grid
            if n1.x == n2.x:
                # c sits between n1 and n2 on the y axis
                coordinates[c] = Vec(n1.x, (n1.y + n2.y)//2)
            elif n1.x == n3.x:
                coordinates[c] = Vec(n1.x, (n1.y + n3.y)//2)
            elif n2.x == n3.x:
                coordinates[c] = Vec(n2.x, (n2.y + n3.y)//2)
            elif n1.y == n2.y:
                coordinates[c] = Vec((n1.x + n2.x)//2, n1.y)
            elif n1.y == n3.y:
                coordinates[c] = Vec((n1.x + n3.x)//2, n1.y)
            elif n3.y == n2.y:
                coordinates[c] = Vec((n3.x + n2.x)//2, n3.y)
            else:
                raise ValueError(f"shit: the 3 neighbors of {c} don't form a T")
        elif len(connections_in_grid) == 2:
            n1, n2 = connections_in_grid
            if n1.x == n2.x:
                coordinates[c] = Vec(n1.x, (n1.y + n2.y)//2)
            elif n1.y == n2.y:
                coordinates[c] = Vec((n1.x + n2.x)//2, n1.y)
            else:
                # two possibilities
                p1 = Vec(n1.x, n2.y)
                p2 = Vec(n2.x, n1.y)
                if p1 in coordinates.inv and p2 not in coordinates.inv:
                    # already taken
                    coordinates[c] = p2
                elif p2 in coordinates.inv and p1 not in coordinates.inv:
                    coordinates[c] = p1
                elif p1 in coordinates.inv and p2 in coordinates.inv:
                    raise ValueError(f"shit: the 2 spots available for {c} are already taken: {p1, p2}")
                else:
                    print(f"ambiguous, try later: {c}, 2 neighbors in grid")
                    queue.append(c)
                    continue
        else:
            print(f"ambiguous, try later: {c}, only 1 neighbor in grid")
            queue.append(c)
            continue

        for n in graph[c]:
            if n not in coordinates and n not in queue:
                queue.append(n)

    return coordinates


def solve1(data):
    from aoc.network import to_digraph, draw_network
    dg = to_digraph(data, nodeattrs={n: {"color": "red"} for n in [1, 2, 3, 2026]})
    draw_network(dg, "graph.html", height="1500px")
    # look at the thing and eyeball the middle lol


def solve2(data):
    pass


if __name__ == "__main__":
    main(parse, solve1, solve2)
