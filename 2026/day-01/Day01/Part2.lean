import Std
import Day01.Util

def part2 (lines : Array String) : Nat :=
  Id.run do
    let sorted := linesMostOccuring lines
    let bottomThree := sorted.reverse.take 3
    return bottomThree.foldl (fun acc entry => acc * entry) 1