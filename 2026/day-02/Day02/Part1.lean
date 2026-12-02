import Std
import Day02.Util

def part1 (instructions : String) : Nat :=
  let chars := 'r' :: instructions.toList
  (chars.zip (chars.drop 1)).map (fun (a, b) => distance a b) |>.sum

  