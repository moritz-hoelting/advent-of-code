import Std
import Day03.Util

def part1 (grid : Grid) : Nat :=
  Id.run do
    let cells := cellsInRowOrder grid
    let mut count := 0
    for ((x1, y1), idx) in cells.zipIdx do
      for (x2, _) in (cells.drop (idx + 1)).filter (fun (_, y) => y == y1) do
        let diff := x2 - x1
        if grid.contains (x1, y1 + diff) && grid.contains (x2, y1 + diff) then
          count := count + 1
    return count
