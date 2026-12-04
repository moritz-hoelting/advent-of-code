import Day04.Util

def part1 (lines : List String) : Nat :=
  let codes := lines.map parseLine
  (codes.map solveCode).sum
