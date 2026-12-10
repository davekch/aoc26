#!/usr/bin/env python

from aoc import utils
from aoc.cli import main
from aoc.geometry import Vec, neighbours4
from aoc import algos
from aoc.data import GraphABC


class Graph(GraphABC):
    def neighbours(self, node: Vec) -> list[Vec]:
        return [n for n in neighbours4(node) if self.graph[n] in ".S" and n in self.graph]


def parse(raw_data: str):
    fields = raw_data.split("\n\n")
    return [Graph(utils.str_to_grid_dict(f, keybuilder=Vec)) for f in fields]


def solve1(data):
    result = 1
    for field in data:
        partresult = 0
        starts = [pos for pos, c in field.graph.items() if c == "@"]
        for robot in starts:
            # print(f"robot {field.graph[robot]} at {robot}")
            bfs = algos.BFS(field, robot, finished=lambda node, field=field: field.graph[node] == "S")
            finish = {field.graph.get(n): n for n in bfs}["S"]
            path = algos.shortestpath(bfs, robot, finish)
            # print(len(path))
            partresult += len(path) - 1
        result *= partresult
        # print(result)
    return result


def solve2(data):
    pass


if __name__ == "__main__":
    main(parse, solve1, solve2)
