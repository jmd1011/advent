import Std.Data.HashMap
import Std.Data.HashSet

def input_sample := include_str "../../../input/day07_sample"
def input := include_str "../../../input/day07"

namespace Day07

structure Point where
  x : Rat
  y : Rat
deriving Repr, Inhabited, BEq, Hashable

instance : Add Point where
  add p q := { x := p.x + q.x, y := p.y + q.y }

instance : Sub Point where
  sub p q := { x := p.x - q.x, y := p.y - q.y }

instance : Neg Point where
  neg p := { x := -p.x, y := -p.y }

instance : ToString Point where
  toString p := s!"{p.x},{p.y}"

def Point.mid (p q : Point) : Point :=
  { x := (p.x + q.x) / 2, y := (p.y + q.y) / 2 }

def Point.scale (p : Point) (r : Rat) : Point :=
  { x := p.x * r, y := p.y * r }

inductive Instr where
| at (p : Point)
| from (p : Point) (i : String)
| between (i i' : String)
deriving Repr, Inhabited

abbrev InstrMap : Type := Std.HashMap String Instr
abbrev InstrQueue : Type := List (String × Instr)

partial def doInstr (i : Instr) (instrMap : InstrMap) : Option Point := do
  match i with
  | .at p => some p
  | .from p i =>
    let base ← doInstr (← instrMap[i]?) instrMap
    let res ← base + p
    some res
  | .between i' i'' =>
    let p' ← doInstr (← instrMap[i']?) instrMap
    let p'' ← doInstr (← instrMap[i'']?) instrMap
    let res ← p'.mid p''
    some res

def parseRat (s : String) : Rat :=
  -- They're all `Int`s but I need `Rat`s
  (s.dropPrefix? "+" |>.map (·.toString) |>.getD s).toInt!

def parsePoint (coords : String) : Option Point :=
  match coords.splitOn "," with
  | [x, y] => Point.mk (parseRat x) (parseRat y)
  | _ => none

def parseInstr (line : String) : Option (String × Instr) :=
  match line.splitOn " " with
  | [name, "is", "at", coords] => (name, .at ·) <$> parsePoint coords
  | [name, "is", coords, "from", ref] => (name, .from · ref) <$> parsePoint coords
  | [name, "is", "between", ref, "and", ref'] => some (name, .between ref ref')
  | _ => none

def parse (input : String) : InstrMap :=
  Std.HashMap.ofList (input.splitOn "\n" |>.filterMap parseInstr)

def parse2 (input : String) : InstrQueue :=
  input.splitOn "\n" |>.filterMap parseInstr

def part1 (instrMap : InstrMap) : String :=
  match doInstr instrMap["SHOVEL"]! instrMap with
  | some res => toString res
  | none => "failed"

abbrev Terms := Std.HashMap String Rat

structure Equation where
  terms : Terms
  const : Point
deriving Repr, Inhabited

abbrev Solved := Std.HashMap String Equation

def addMul (a : Terms) (k : Rat) (b : Terms) : Terms :=
  b.fold (λ acc name coefficient =>
    let c := acc.getD name 0 + k * coefficient
    if c == 0 then acc.erase name else acc.insert name c) a

def buildEquations (instrQueue : InstrQueue) : List Equation :=
  instrQueue.map λ (name, instr) =>
    match instr with
    | .at p => Equation.mk (Std.HashMap.ofList [(name, 1)]) p
    | .from p i => Equation.mk (Std.HashMap.ofList [(name, 1), (i, -1)]) p
    | .between i' i'' => Equation.mk (Std.HashMap.ofList [(name, 2), (i', -1), (i'', -1)]) (Point.mk 0 0)

-- Eliminate all instances of `solvedTerm` in `equation`.
def eliminate (equation : Equation) (solvedTerm : String) (solvedEquation : Equation) : Equation :=
  match equation.terms[solvedTerm]? with
  | none => equation
  | some coefficient =>
    {
      terms := addMul equation.terms (-coefficient) solvedEquation.terms,
      const := equation.const - solvedEquation.const.scale coefficient
    }

def solve (equations : List Equation) : Solved :=
  equations.foldl (λ solved eq =>
    let eq' := solved.fold eliminate eq
    match eq'.terms.toList with
    | [] => solved
    | (toSolve, coefficient) :: _ =>
     let solvedEq :=
       { terms := eq'.terms.map (λ _ c => c / coefficient), const := eq'.const.scale (1 / coefficient) }
     (solved.map λ _ other => eliminate other toSolve solvedEq).insert toSolve solvedEq
   ) {}

def part2 (instrQueue : InstrQueue) : String :=
  let equations := buildEquations instrQueue
  let res := solve equations
  toString res["X"]!.const

end Day07

def main : IO Unit := do
  IO.println s!"{Day07.part1 (Day07.parse input)}"
  IO.println s!"{Day07.part2 (Day07.parse2 input)}"

#guard Day07.part1 (Day07.parse input_sample) == "10185,13797"
#guard Day07.part1 (Day07.parse input) == "10475,11012"
#guard Day07.part2 (Day07.parse2 input) == "14327,13754"
