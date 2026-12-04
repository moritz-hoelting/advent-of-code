import Day04.Util

def part2 (lines : List String) : Nat :=
  let code := parseLine (String.join lines)
  solveCode code
