#!/usr/bin/env python

from aoc import utils
from aoc.cli import main
from aoc.geometry import Vec, neighbours4, Direction
from bidict import bidict
import time


symbols = {
    "-": "─",
    "|": "│",
    "F": "┌",
    "7": "┐",
    "L": "└",
    "J": "┘",
}

connections = bidict({
    symbols["-"]: frozenset({Direction.W, Direction.E}),
    symbols["|"]: frozenset({Direction.N, Direction.S}),
    symbols["F"]: frozenset({Direction.E, Direction.S}),
    symbols["7"]: frozenset({Direction.W, Direction.S}),
    symbols["L"]: frozenset({Direction.N, Direction.E}),
    symbols["J"]: frozenset({Direction.N, Direction.W}),
    "#": frozenset({}),
})

costs = {
    symbols["|"]: 2,
    symbols["-"]: 3,
    symbols["F"]: 5,
    symbols["7"]: 7,
    symbols["L"]: 11,
    symbols["J"]: 13,
}

def parse(raw_data: str):
    for asc, uni in symbols.items():
        raw_data = raw_data.replace(asc, uni)
    return utils.str_to_grid_dict(raw_data, keybuilder=Vec)


def fill_grid(grid: dict):
    done = False
    while not done:
        done = True
        for pos, s in grid.items():
            if s != ".":
                continue
            neighbours = [n for n in neighbours4(pos) if n in grid]

            # check if we are in a corner
            tileneighbors = [n for n in neighbours if grid[n] != "#"]
            if len(tileneighbors) == 2:
                # calc directions in which these neighbors sit
                incoming = frozenset({pos-n for n in tileneighbors})
                grid[pos] = connections.inverse[frozenset({Direction.N, Direction.S, Direction.E, Direction.W}) - incoming]
                done = False
                continue

            # get the directions from which there are connections coming in
            incoming = set()
            possible_outgoing = set()
            for n in neighbours:
                if grid[n] == ".":
                    possible_outgoing.add(n - pos)
                    continue
                outgoing = connections[grid[n]]
                # check if any of the connections point to the current pos
                for o in outgoing:
                    if n + o == pos:
                        incoming.add(-o)
                        possible_outgoing.add(-o)
                        break
            # if there are exactly two incoming connections, this tile is fixed
            if len(incoming) == 2:
                grid[pos] = connections.inverse[frozenset(incoming)]
                done = False
                continue
            # if there are exactly 2 possible outgoing connections, this tile is fixed
            if len(possible_outgoing) == 2:
                grid[pos] = connections.inverse[frozenset(possible_outgoing)]
                done = False
                continue

        # print(utils.dictgrid_to_str(grid, keybuilder=Vec))
        # time.sleep(0.1)


def calculate_cost(grid: dict) -> int:
    cost = 0
    for (x,y), s in grid.items():
        cost += costs.get(s, 0) * (1 + 1000*x + y)
    return cost

def solve1(data):
    fill_grid(data)
    gridstr = utils.dictgrid_to_str(data, keybuilder=Vec)
    # print(gridstr)
    with open("solution.txt", "w") as f:
        f.write(gridstr)
    # print(len([s for s in data.values() if s == "."]))
    return calculate_cost(data)


def solve2(data):
    pass


if __name__ == "__main__":
    main(parse, solve1, solve2)
