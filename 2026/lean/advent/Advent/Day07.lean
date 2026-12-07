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

instance : Mul Point where
  mul p q := { x := p.x * q.x, y := p.y * q.y }

instance : ToString Point where
  toString p := s!"{p.x},{p.y}"

def Point.mid (p q : Point) : Point :=
  { x := (p.x + q.x) / 2, y := (p.y + q.y) / 2 }

def Point.unmid (p q : Point) : Point :=
  { x := 2 * p.x - q.x, y := 2 * p.y - q.y }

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

def doInstr' (i : Instr) (map : Map) : Option Point := do
  match i with
  | .at p => some p
  | .from p i =>
    let base ← map[i]?
    let res ← base + p
    some res
  | .between i' i'' =>
    let p' ← map[i']?
    let p'' ← map[i'']?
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

partial def step (target : String) (queue : InstrQueue) (map : Map) : Map :=
  if target ∈ map then
    map
  else

  match queue with
  | [] => map
  | (name, instr) :: rest =>
    -- Try to handle (name, instr) if possible. If not, stick it back in the
    -- queue. If the instruction depends on an instruction which we can't
    -- resolve, insert an inverse instruction where possible.

    -- For example, if P is between Q and R but we don't know what Q is, put a
    -- new instruction in saying that Q is `unmid P R`.
    match instr with
    | .at p =>
      step target rest (map.insert name p)
    | .from p i =>
      if name ∈ map && i ∈ map then
        -- We've already resolved this, can ignore it.
        step target rest map
      else if i ∈ map then
        -- i is already in there, just compute as usual.
        let res := map[i]! + p
        step target rest (map.insert name res)
      else if name ∈ map then
        -- name has already been computed, so we can compute i by subtracting
        -- `p` from `map[name]`.
        let nameP := map[name]!
        let res := nameP - p
        step target rest (map.insert i res)
      else
        -- We don't have enough information yet, throw this at the end of the
        -- queue AND throw in the inverse.
        -- We should probably make sure we don't hit a fixed point...but I'll
        -- deal with that later.
        step target (rest ++ [(name, instr)]) map
    | .between i' i'' => Id.run do
      if i' == target then
        dbg_trace s!"HEY WE'RE LOOKING AT IT: {name} is {repr instr}"
        dbg_trace s!"queue size: {queue.length}, rest.head = {repr rest.head!}"
        dbg_trace s!"map: {repr map}"

      if name ∈ map then
        if i' ∈ map && i'' ∈ map then
          -- All of them have been computed, ignore.
          step target rest map
        else if i' ∈ map then
          -- We know name and i', so we can calculate i'' using name[map].`unmid`.
          let p := map[name]!
          let p' := map[i']!
          let p'' := p.unmid p'
          step target rest (map.insert i'' p'')
        else if i'' ∈ map then
          -- We know name and i'', so we can calculate i' using name[map].`unmid`.
          let p := map[name]!
          let p'' := map[i'']!
          let p' := p.unmid p''
          step target rest (map.insert i' p')
        else
          -- We know name but nothing else. We can set up `unmid`s here and then
          -- process the rest of the queue.
          -- let p' := Instr.unmid name i'
          -- let p'' := Instr.unmid name i''
          -- step target (rest ++ [(i', p'), (i'', p'')]) map

          -- Changed my mind, let's try it without unmid. In that case, we just
          -- try to handle this later.
          step target (rest ++ [(name, instr)]) map
      else if i' ∈ map && i'' ∈ map then
        -- Compute name as normal
        let p' := map[i']!
        let p'' := map[i'']!
        let p := p'.mid p''
        step target rest (map.insert name p)
      -- else if i' ∈ map then
      --   -- We only know i'. We can create an unmid here but is it useful? I
      --   -- don't think so, but I'll come back to this.
      --   -- TODO
      --   step target rest (map.insert name p)
      -- else if i'' ∈ map then
      --   -- Again,
      else
        -- We don't know enough, throw this at the end...but maybe we should
        -- also build an unmid?
        step target (rest ++ [(name, instr)]) map
    -- | .unmid _ _ => sorry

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

partial def step' (queue : InstrQueue) (m : Map) : InstrQueue × Map :=
  match queue with
  | [] => (queue, m)
  | instrs =>
    instrs.foldl (λ (unresolved, m) (name, instr) =>
      match doInstr' instr m with
      | some p => (unresolved, m.insert name p)
      | none => ((name, instr) :: unresolved, m)
    ) ([], m)

partial def runStep' (queue : InstrQueue) (m : Map) : InstrQueue × Map :=
  let (queue', map') := step' queue m

  if queue'.length == queue.length then
    (queue, m)
  else
    runStep' queue' map'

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
