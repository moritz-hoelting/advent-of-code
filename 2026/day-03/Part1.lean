import Std
import Day03

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let grid := parseLines lines
  let result := part1 grid
  IO.println s!"Part 1: {result}"