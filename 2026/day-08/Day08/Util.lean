def parseInput (lines : List String) : String × Nat × Nat :=
  Id.run do
    let seed := (lines[0]!).splitOn ": " |>.getLast!
    let passwordStart := ((lines[1]!).splitOn ": ").getLast!.toNat!
    let passwordLength := ((lines[2]!).splitOn ": ").getLast!.toNat!
    return (seed, passwordStart, passwordLength)
