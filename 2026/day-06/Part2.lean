import Std
import Day06

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let (x, y) := part2 lines.toList 2026 (47, 30) (29, 59) (56, 35)
  IO.println s!"Part 2: {x},{y}"