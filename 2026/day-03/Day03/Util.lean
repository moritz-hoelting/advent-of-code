import Std

abbrev Grid :=
  Std.HashSet (Nat × Nat)

def parseLines (lines : Array String) : Grid :=
  Id.run do
    let mut grid : Grid := {}
    for (line, j) in lines.zipIdx do
      for (char, i) in line.toList.zipIdx do
        if char == '#' then
          grid := grid.insert (i, j)
    return grid

def cellsInRowOrder (grid : Grid) : List (Nat × Nat) :=
  grid.toList.mergeSort fun a b => a.1 < b.1 || (a.1 == b.1 && a.2 ≤ b.2)