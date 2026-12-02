#!/usr/bin/env -S uv run
# /// script
# requires-python = ">=3.13"
# dependencies = []
# ///

from pathlib import Path
from itertools import cycle

INPUT_FILEPATH = (p := Path(__file__)).parent/".."/"inputs"/f"{p.stem}.txt"

ROAD_PATTERN = "roygbv"

def part_1(input_data: str):
    tracker = enumerate(cycle(ROAD_PATTERN))
    next(tracker)
    for step_color in input_data:
        while True:
            (dist, road_color) = next(tracker)
            if road_color == step_color:
                break
    print("Part 1:", dist)

def part_2(input_data: str):
    """
    One trick is to reorder the instructions and then use part 1 algorithm on
    them. Maximum is always to go from the color we are to the same color. When
    there is no more instructions to reach this color, we have to reach the
    color just before this one. In the road pattern, we have to look at the
    color before the one we are, so we look in reverse in the road pattern list.
    This provide a color ordering. We map that to a sort key function to reorder
    the instructions.
    """
    tracker = enumerate(cycle(ROAD_PATTERN))
    next(tracker)
    # Map from color to its sort key
    keys = {col: idx for (idx, col) in enumerate(ROAD_PATTERN[0] + ROAD_PATTERN[-1:0:-1])}
    instructions = sorted(input_data, key=keys.get)
    for step_color in instructions:
        while True:
            (dist, road_color) = next(tracker)
            if road_color == step_color:
                break
    print("Part 2:", dist)

if __name__ == "__main__":
    file_data = INPUT_FILEPATH.read_text()
    part_1(file_data)
    part_2(file_data)
