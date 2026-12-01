#!/usr/bin/env -S uv run
# /// script
# requires-python = ">=3.13"
# dependencies = [
#     # "z3-solver==4.15.4", # Example
# ]
# ///

from pathlib import Path
from collections import Counter
from math import prod

INPUT_FILEPATH = (p := Path(__file__)).parent/".."/"inputs"/f"{p.stem}.txt"


def part_1(input_data: str):
    most_common = [int(fst)
                   for (fst, _) in Counter(input_data.splitlines()).most_common(3)]
    print("Part 1:", prod(most_common))

def part_2(input_data: str):
    least_common = [int(fst)
                    for (fst, _) in Counter(input_data.splitlines()).most_common()][-3:]
    print("Part 2:", prod(least_common))

if __name__ == "__main__":
    file_data = INPUT_FILEPATH.read_text()
    part_1(file_data)
    part_2(file_data)
