import Std
import Day05

def main : IO Unit := do
  let contents ← IO.FS.readFile "input.txt"
  let result := part2 (contents.trimAscii.toString)
  IO.println s!"Part 2: {result}"