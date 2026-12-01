import Std
import Day01

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let result := part1 lines
  IO.println s!"Part 1: {result}"