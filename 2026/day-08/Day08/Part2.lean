import Day08.Util

def blockStart (seedLength n : Nat) : Nat :=
  seedLength + n * (n - 1) / 2

partial def findUpper (seedLength p hi : Nat) : Nat :=
  if blockStart seedLength hi > p then hi else findUpper seedLength p (hi * 2)

partial def findStep (seedLength p lo hi : Nat) : Nat :=
  if hi - lo <= 1 then lo
  else
    let mid := (lo + hi) / 2
    if blockStart seedLength mid <= p then findStep seedLength p mid hi
    else findStep seedLength p lo mid

partial def charAt (seed : List Char) (p : Nat) : Char :=
  let seedLength := seed.length
  if p < seedLength then seed[p]!
  else
    let hi := findUpper seedLength p 1
    let n := findStep seedLength p 1 hi
    let offset := p - blockStart seedLength n
    let sourcePosition := 2 * n - 2 - offset
    charAt seed sourcePosition

def computePart2 (s : String) (passwordStart passwordLength : Nat) : String :=
  let seed := s.toList
  let chars := (List.range passwordLength).map fun i => charAt seed (passwordStart - 1 + i)
  String.ofList chars

def part2 (lines : List String) : String :=
  let (seed, passwordStart, passwordLength) := parseInput lines
  computePart2 seed (passwordStart + 100000000000000) passwordLength
