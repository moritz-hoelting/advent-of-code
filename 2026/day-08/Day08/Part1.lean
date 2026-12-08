import Day08.Util

def step (s : String) (start length : Nat) : String :=
  let chars := s.toList
  let segment := chars.drop (start - 1) |>.take length
  let result := chars ++ segment.reverse
  String.ofList result

partial def applyUntil (s : String) (targetLength : Nat) (n : Nat := 1) : String :=
  if s.length >= targetLength then s else applyUntil (step s n n) targetLength (n + 1)

def part1 (lines : List String) : String :=
  let (seed, passwordStart, passwordLength) := parseInput lines
  let result := applyUntil seed (passwordStart + passwordLength)
  let remaining := result.drop (passwordStart - 1)
  remaining.take passwordLength |>.toString
