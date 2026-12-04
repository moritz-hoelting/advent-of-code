import Std
import Day04

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let result := part2 lines.toList
  IO.println s!"Part 2: {result}"