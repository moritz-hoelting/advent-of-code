import Std
import Day08

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let result := part1 lines.toList
  IO.println s!"Part 1: {result}"
