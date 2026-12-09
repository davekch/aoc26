import pytest
from solver import parse, solve1, solve2, symbols
from aoc import utils
from aoc.geometry import Vec

TESTDATAS = [
"""...#..
......
F...F.
L..7..
......
...#..
""",

"""F-7
|#|
L-J
""",

"""..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
"""
]

@pytest.fixture
def parsed_data():
    return map(parse, TESTDATAS)


def test_parse():
    data = parse(TESTDATAS[0])
    # asserts go here

def test_fill(parsed_data):
    parsed_data = next(parsed_data)  # check only first example
    expected = """F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ
"""
    solve1(parsed_data)
    result = utils.dictgrid_to_str(parsed_data, keybuilder=Vec)
    for asc, uni in symbols.items():
        result = result.replace(uni, asc)
    assert expected == result

# PART 1
def test_solve1(parsed_data):
    solutions = map(solve1, parsed_data)
    expected = [290521, 50104, 1853455]
    for s, e in zip(solutions, expected):
        assert s == e


# PART 2
def test_solve2(parsed_data):
    solution = solve2(parsed_data)
    # asserts go here
