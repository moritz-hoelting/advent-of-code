import Std
import Day07.Util

def instructionNames (instructions : Instructions) : List String :=
  instructions.flatMap fun (name, instruction) =>
    name ::
      match instruction with
      | Instruction.at _ =>
        [
          name,
        ]
      | Instruction.offset _ _ refName => [name, refName]
      | Instruction.between a b => [name, a, b]

def xVar (name : String) : String :=
  "x_" ++ name

def yVar (name : String) : String :=
  "y_" ++ name

def exactHalf (a b : String) : String :=
  let sum := s!"(+ {a} {b})"
  s!"(/ {sum} 2)"

def instructionConstraint (name : String) (instruction : Instruction) : String :=
  let x := xVar name
  let y := yVar name
  match instruction with
  | Instruction.at (cx, cy) => s!"(assert (= {x} {cx}))\n(assert (= {y} {cy}))\n"
  | Instruction.offset dx dy refName =>
    s!"(assert (= {x} (+ {xVar refName} {dx})))\n" ++ s!"(assert (= {y} (+ {yVar refName} {dy})))\n"
  | Instruction.between a b =>
    s!"(assert (= {x} {exactHalf (xVar a) (xVar b)}))\n" ++
      s!"(assert (= {y} {exactHalf (yVar a) (yVar b)}))\n"

def generateSMT (instructions : Instructions) (target : String) : String :=
  Id.run do
    let names := instructionNames instructions |>.eraseDups
    let mut result := "(set-logic QF_LRA)\n"
    for name in names do
      result :=
        result ++ s!"(declare-const {xVar name} Real)\n" ++ s!"(declare-const {yVar name} Real)\n"
    for (name, instruction) in instructions do
      result := result ++ instructionConstraint name instruction
    result :=
      result ++ s!"(assert (is_int x_{target}))\n" ++ s!"(assert (is_int y_{target}))\n" ++
        "(check-sat)\n" ++
        s!"(get-value ((to_int x_{target}) (to_int y_{target})))\n"
    return result

def smtTokens (s : String) : List String :=
  Id.run do
    let mut tokens := []
    let mut current := ""
    for c in s.toList do
      if c == '(' || c == ')' || c == ' ' || c == '\n' || c == '\r' || c == '\t' then
        if current != "" then
          tokens := tokens ++ [current]
          current := ""
      else
        current := current.push c
    if current != "" then
      tokens := tokens ++ [current]
    return tokens

def solveZ3 (instructions : Instructions) (target : String) : IO (Option Coordinate) := do
  let smt := generateSMT instructions target
  let output <- IO.Process.output { cmd := "z3", args := #["-in"] } (some smt)
  if output.stdout.startsWith "unsat" then
    return none
  if output.stdout.startsWith "unknown" then
    throw <| IO.userError "Z3 returned unknown"
  if output.exitCode != 0 then
    throw <| IO.userError output.stderr
  let values := (smtTokens output.stdout).filterMap (fun s => s.toInt?)
  match values with
  | [x, y] =>
    return some (x, y)
  | _ =>
    throw <| IO.userError s!"Unexpected Z3 output: {output.stdout}"

def part2 (lines : List String) (target : String) : IO Coordinate := do
  let instructions := lines.filterMap parseInstruction
  match <- solveZ3 instructions target with
  | some coord =>
    pure coord
  | none =>
    throw <| IO.userError "Constraints are unsatisfiable"
