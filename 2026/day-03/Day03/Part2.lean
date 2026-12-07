import Std
import Day03.Util

def canonicalSquare (a b c d : Nat × Nat) : List (Nat × Nat) :=
  [a, b, c, d].mergeSort (fun p q => p.1 < q.1 || (p.1 == q.1 && p.2 ≤ q.2))

def part2 (grid : Grid) : Nat :=
  Id.run do
    let cells := cellsInRowOrder grid
    let mut count := 0
    let mut seen : Std.HashSet (List (Nat × Nat)) := {}
    for ((x1, y1), idx) in cells.zipIdx do
      for (x2, y2) in cells.drop (idx + 1) do
        let diffX : Int := Int.ofNat x2 - Int.ofNat x1
        let diffY : Int := Int.ofNat y2 - Int.ofNat y1
        let newX1 := Int.ofNat x1 - diffY
        let newY1 := Int.ofNat y1 + diffX
        let newX2 := Int.ofNat x2 - diffY
        let newY2 := Int.ofNat y2 + diffX
        if newX1 >= 0 && newY1 >= 0 && newX2 >= 0 && newY2 >= 0 then
          if
              grid.contains (newX1.toNat, newY1.toNat) &&
                grid.contains (newX2.toNat, newY2.toNat) then
            let square :=
              canonicalSquare (x1, y1) (x2, y2) (newX1.toNat, newY1.toNat)
                (newX2.toNat, newY2.toNat)
            if !seen.contains square then
              seen := seen.insert square
              count := count + 1
              /-dbg_trace s!"count: {count} {(x1, y1)} {(x2, y2)} {(x1 + diffY, y1 + diffX)} {(x2 + diffY, y2 + diffX)}"-/
    return count
