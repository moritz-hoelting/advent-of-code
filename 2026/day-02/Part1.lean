import Std
import Day02

def main : IO Unit := do
  let contents ← IO.FS.readFile "input.txt"
  let result := part1 (contents.trimAscii.toString)
  IO.println s!"Part 1: {result}"