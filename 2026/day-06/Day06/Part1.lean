import Std
import Day06.Util

def part1 (lines : List String) : Nat :=
  let connections := lines.map parseLine
  let adjacency : Graph := toAdjacency connections
  let (grid, (width, height)) := reconstructGrid adjacency
  grid.get! (width / 2, height / 2)
