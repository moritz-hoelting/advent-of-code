import Std
import Day02.Util

def bestKey (map : Std.HashMap Char Nat) (current : Char) : Char :=
  Id.run do
    let entries : List (Char × Nat) := map.toList
    let nonZero := entries.filter (fun entry => entry.2 != 0)
    let first := nonZero.head!
    let best :=
      nonZero.foldl
        (fun best entry =>
          if distance current entry.1 > distance current best.1 then entry else best)
        first
    return best.1

def part2 (instructions : String) : Nat :=
  Id.run do
    let mut counts : Std.HashMap Char Nat := {}
    let mut dist : Nat := 0
    let chars := instructions.toList
    for c in chars do
      let oldCount := counts.getD c 0
      counts := counts.insert c (oldCount + 1)
    let mut current : Char := 'r'
    while counts.toList.any (fun (_, value) => value != 0) do
      let selected := bestKey counts current
      let oldCount := counts.get! selected
      counts := counts.insert selected (oldCount - 1)
      let diff := distance current selected
      dist := dist + diff
      current := selected
    dist