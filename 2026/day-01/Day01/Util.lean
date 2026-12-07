import Std

def linesMostOccuring (lines : Array String) : List Nat :=
  Id.run do
    let mut counts : Std.HashMap Nat Nat := {}
    for line in lines do
      match line.trimAscii.toNat? with
      | some n =>
        let oldCount := counts.getD n 0
        counts := counts.insert n (oldCount + 1)
      | none =>
        pure ()
    let entries := counts.toList
    let sorted := entries.mergeSort fun a b => a.2 >= b.2
    return sorted.map fun e => e.1