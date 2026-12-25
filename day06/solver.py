#!/usr/bin/env python

from aoc import utils
from aoc.cli import main
from aoc.geometry import Vec
from collections import defaultdict
from bidict import bidict


def plot_graph(graph):
    from aoc.network import to_digraph, draw_network
    dg = to_digraph(graph)
    draw_network(dg, "graph.html", height="1500px")


def parse(raw_data: str):
    g = defaultdict(set)
    for line in raw_data.splitlines():
        n, cs = line.split("-")
        node = int(n)
        connections = {int(c) for c in cs.split(",")}
        g[node] |= connections
        for c in connections:
            g[c].add(node)
    # plot_graph(g)
    return spiral_fix(g)


def spiral_fix(graph: dict) -> bidict:
    coordinates = bidict({})  # mapping of nodes to coordinates
    corners = [n for n in graph if len(graph[n]) == 2]
    # choose one corner to start with
    current_node = corners[0]
    current_pos = Vec(0,0)
    current_dir = Vec(1,0)
    coordinates[current_node] = current_pos
    while len(graph) != len(coordinates):
        unfixed_neighbors = [n for n in graph[current_node] if n not in coordinates]
        # print(f"{current_node=}, {current_pos=}, {current_dir=}, {unfixed_neighbors=}")
        forward_left_pos = current_pos + current_dir + current_dir.rot90().rot90().rot90()
        two_forward_pos = current_pos + 2 * current_dir
        for n in unfixed_neighbors:
            # print(f"check out neighbor {n=}")
            if (
                len(graph[n]) == 2
                or (
                    len([nn for nn in graph[n] if nn not in coordinates]) == 1
                    and coordinates.inverse[two_forward_pos] in graph[n]
                )
            ):
                # print("corner or inner corner")
                current_node = n
                current_pos += current_dir
                current_dir = current_dir.rot90()
                break
            elif len(graph[n]) == 3:
                # print("edge")
                current_node = n
                current_pos += current_dir
                break
            else:
                if forward_left_pos in coordinates.inverse and coordinates.inverse[forward_left_pos] in graph[n]:
                    # print("inner edge")
                    current_node = n
                    current_pos += current_dir
                    break
        else:
            raise ValueError("could not place any neighbor")

        coordinates[current_node] = current_pos
    return coordinates


def solve1(coordinates):
    minx, maxx, miny, maxy = utils.corners(coordinates.inverse)
    middle = Vec((minx + maxx)//2, (miny + maxy)//2)
    return coordinates.inverse[middle]


def solve2(coordinates, constraints=None):
    constraints = constraints or {
        1: Vec(47, 30),
        2: Vec(29, 59),
        3: Vec(56, 35),
    }

    # shift
    shift_vec = constraints[1] - coordinates[1]
    coordinates = {n: c + shift_vec for n, c in coordinates.items()}
    assert coordinates[1] == constraints[1]

    # rotate
    # move 1 to the origin and get the angle by which we need to rotate
    angle = (coordinates[2] - coordinates[1]).angle(constraints[2] - coordinates[1])
    coordinates = {
        n: (c - coordinates[1]).rotate(angle) + coordinates[1] for n, c in coordinates.items()
    }
    assert coordinates[1] == constraints[1]
    assert coordinates[2].snap_to_int() == constraints[2]

    # mirror
    # get the angle between the mirror axis and the x-axis
    angle2 = (coordinates[2] - coordinates[1]).angle(Vec(1, 0))
    # move 1 to origin, rotate the mirror axis onto the x-axis, mirror on the x-axis, then transform back
    # step 1 move the mirror axis onto x-axis
    coordinates = {
        n: (c - constraints[1]).rotate(-angle2) for n, c in coordinates.items()
    }
    # step 2 mirror
    coordinates = {
        n: Vec(c.x, -c.y) for n, c in coordinates.items()
    }
    # step 3 rotate + translate back
    coordinates = {
        n: c.rotate(angle2) + constraints[1] for n, c in coordinates.items()
    }
    assert coordinates[1] == constraints[1]
    assert coordinates[2].snap_to_int() == constraints[2]
    assert coordinates[3].snap_to_int() == constraints[3]

    target = coordinates[2026].snap_to_int()
    return f"{target.x},{target.y}"


if __name__ == "__main__":
    main(parse, solve1, solve2)
