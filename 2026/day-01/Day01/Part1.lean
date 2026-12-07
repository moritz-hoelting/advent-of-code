import Std
import Day01.Util

def part1 (lines : Array String) : Nat :=
  Id.run do
    let sorted := linesMostOccuring lines
    let topThree := sorted.take 3
    return topThree.foldl (fun acc entry => acc * entry) 1