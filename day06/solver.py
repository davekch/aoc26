#!/usr/bin/env python

from aoc import utils
from aoc.cli import main
from aoc.geometry import Vec
from collections import defaultdict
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


def solve1(data):
    coordinates = spiral_fix(data)
    minx, maxx, miny, maxy = utils.corners(coordinates.inverse)
    middle = Vec((minx + maxx)//2, (miny + maxy)//2)

    # from aoc.network import to_digraph, draw_network
    # dg = to_digraph(data, nodeattrs={n: {"color": "red"} for n in coordinates})
    # draw_network(dg, "graph.html", height="1500px")
    # # look at the thing and eyeball the middle lol

    return coordinates.inverse[middle]


def solve2(data):
    pass


if __name__ == "__main__":
    main(parse, solve1, solve2)
