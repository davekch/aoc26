import pytest
from solver import parse, solve1, solve2
from aoc.geometry import Vec

TESTDATA = """7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"""

@pytest.fixture
def parsed_data():
    return parse(TESTDATA)


def test_parse():
    data = parse(TESTDATA)
    # asserts go here


# PART 1
def test_solve1(parsed_data):
    solution = solve1(parsed_data)
    assert solution == 6


# PART 2
def test_solve2(parsed_data):
    test_constraints = {
        1: Vec(11, 20),
        2: Vec(10, 22),
        3: Vec(12, 20),
    }
    solution = solve2(parsed_data, constraints=test_constraints)
    assert solution == "12,22"
