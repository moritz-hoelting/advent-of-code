import Std
import Day01

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let result := part2 lines
  IO.println s!"Part 2: {result}"