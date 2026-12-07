import Std
import Day07.Util

def getPosition
    (instructions : Std.HashMap String Instruction)
    (position : String)
    (fuel : Nat := 100) : Option Coordinate :=
  match fuel with
  | 0 => none
  | fuel + 1 =>
    match instructions.get? position with
    | none => none
    | some instruction =>
      match instruction with
      | Instruction.at coord =>
          some coord

      | Instruction.offset dx dy refName =>
          match getPosition instructions refName fuel with
          | none => none
          | some pos =>
              some (pos.1 + dx, pos.2 + dy)

      | Instruction.between a b =>
          match getPosition instructions a fuel with
          | none => none
          | some posA =>
              match getPosition instructions b fuel with
              | none => none
              | some posB =>
                  some (
                    posA.1 + (posB.1 - posA.1) / 2,
                    posA.2 + (posB.2 - posA.2) / 2
                  )

def part1 (lines : List String) : Coordinate :=
  let instructions := lines.filterMap parseInstruction
  let instructions := instructions.foldl
    (fun map (name, instruction) =>
      map.insert name instruction)
    ({} : Std.HashMap String Instruction)
  (getPosition instructions "SHOVEL").getD (0, 0)
