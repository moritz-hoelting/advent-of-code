import Day05.Util

def part1 (line : String) : Nat :=
  let buttons := parseButtons line
  (combinationsUpTo buttons 3).map pressButtons |>.toList.eraseDups.sum
