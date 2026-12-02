def instructionValue (c : Char) : Nat :=
  match c with
  | 'r' => 6
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | _   => 0


def distance (a b : Char) : Nat :=
  let diff := instructionValue b + 6 - instructionValue a
  let diffMod := diff % 6
  if diffMod == 0 then 6 else diffMod