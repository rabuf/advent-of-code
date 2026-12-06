from math import ceil

from pytest import mark

from aoc2026.day04 import part1, gen_instruction_alt, validate_instructions
3 + 2 + 5 + 4 + 1 + 1
inputs = [
    ("rgbrgbrgbr", "rgb", 3),
    ("?rv", "vr", 2),
    ("o??v???y", "oryvr", 5),
    ("??bg?v??", "rvbg", 4),
    ("??b?????", "b", 1),
    ("???", "r", 1)
]

mine = [
    "ob?v?r?"
]

def test_part1():
    codes = [c for c, _, _ in inputs]
    assert part1(codes) == 16

@mark.parametrize("code, instruction, length", inputs)
def test_generation(code, instruction, length):
    result = gen_instruction_alt(code)
    assert result == instruction
    assert len(result) == length

@mark.parametrize("code", mine)
def test_mine(code):
    n = len(code)
    result = gen_instruction_alt(code)
    generated = result * ceil(n // len(result))
    generated = generated[0:n]
    print(generated)
    print(code, result)
    assert validate_instructions(code, result)
