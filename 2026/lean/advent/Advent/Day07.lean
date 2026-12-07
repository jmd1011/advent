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
deriving Repr, Inhabited, BEq, Hashable

abbrev InstrMap : Type := Std.HashMap String Instr
abbrev InstrQueue : Type := List (String × Instr)
abbrev Map : Type := Std.HashMap String Point

def containsTarget (i : Instr) (target : String) : Bool :=
  match i with
  | .at _ => false
  | .from _ i => i == target
  | .between i i' => i == target || i' == target

def getNeighbors (i : Instr) : List String :=
  match i with
  | .at _ => []
  | .from _ i => [i]
  | .between i i' => [i, i']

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

abbrev InstrSet : Type := Std.HashSet (String × Instr)

partial def buildCommunity (queue : List String)
                           (instrQueue : InstrQueue)
                           (res : InstrSet)
                           (seen : Std.HashSet String) : InstrSet :=
  match queue with
  | [] => res
  | target :: rest =>
    -- Get all instructions which are at all related to the target that we haven't seen before.
    let relevant := instrQueue.filter λ (name, instr) => name == target || containsTarget instr target
    let nRelevant := relevant.filter (!res.contains ·)
    let nRes := res.insertMany nRelevant

    let nTargets := nRelevant.map (·.1)

    let seen' := seen.insertMany nTargets

    -- Now we've added all the instructions related to target, but we also need
    -- to add all the instructions related to the neighbors.
    let allNeighbors := nRelevant.map (λ (name, instr) => (name, getNeighbors instr))
    let neighborTargets := allNeighbors.map (·.2) |>.flatten |>.filter (!seen'.contains ·)
    -- nTargets is the list of names in the instruction for which we haven't yet
    -- searched. These are the neighbors.

    let allNewTargets := nTargets ++ neighborTargets
    let seen'' := seen'.insertMany allNewTargets

    buildCommunity (rest ++ allNewTargets) instrQueue nRes seen''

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

def solve (equations : List Equation) (solved : Solved) : Solved :=
  match equations with
  | [] => solved
  | eq :: rest =>
    let solvedTerms := eq.terms.toList.filter (·.1 ∈ solved)
    let equation' := solvedTerms.foldl (λ acc (st, _) => eliminate acc st solved[st]!) eq
    if equation'.terms.isEmpty then
      solve rest solved
    else
      let (toSolve, coefficient) := equation'.terms.toList.head!
      let terms' := equation'.terms.map (λ _ c => c * (1 / coefficient))
      let const' := equation'.const.scale (1 / coefficient)
      let equation'' := Equation.mk terms' const'
      let solved' := solved.map (λ _ seq => eliminate seq toSolve equation'')
      solve rest (solved'.insert toSolve equation'')

def part2 (instrQueue : InstrQueue) : String :=
  let community := buildCommunity ["X"] instrQueue {} {"X"}
  let equations := buildEquations community.toList
  let res := solve equations {}
  toString res["X"]!.const

end Day07

def main : IO Unit := do
  IO.println s!"{Day07.part1 (Day07.parse input)}"
  IO.println s!"{Day07.part2 (Day07.parse2 input)}"

#guard Day07.part1 (Day07.parse input_sample) == "10185,13797"
#guard Day07.part1 (Day07.parse input) == "10475,11012"
#guard Day07.part2 (Day07.parse2 input) == "14327,13754"
