import Std.Data.HashMap
import Std.Data.TreeSet

def input_sample := include_str "../../../input/day09_sample"
def input_sample_big := include_str "../../../input/day09_sample_big"
def input := include_str "../../../input/day09"

namespace Day09

structure Point where
  row : Nat
  col : Nat
deriving Repr, Inhabited, Ord, BEq, Hashable

instance : Add Point where
  add p p' := ⟨p.row + p'.row, p.col + p'.col⟩

instance : Sub Point where
  sub p p' := ⟨p.row - p'.row, p.col - p'.col⟩

def Point.up (p : Point) : Option Point :=
  match p with
  | ⟨0, _⟩ => none
  | ⟨row, col⟩ => some ⟨row - 1, col⟩

def Point.down (p : Point) (N : Nat) : Option Point :=
  if p.row + 1 ≥ N then none else some ⟨p.row + 1, p.col⟩

def Point.left (p : Point) : Option Point :=
  match p with
  | ⟨_, 0⟩ => none
  | ⟨row, col⟩ => some ⟨row, col - 1⟩

def Point.right (p : Point) (N : Nat) : Option Point :=
  if p.col + 1 ≥ N then none else some ⟨p.row, p.col + 1⟩

inductive Shape where
| unknown
| blocked
| pipe
| hyphen
| F
| seven
| L
| J
deriving Repr, Inhabited, Ord, BEq

def toShape : Char → Shape
| '.' => .unknown
| '#' => .blocked
| '|' => .pipe
| '-' => .hyphen
| 'F' => .F
| '7' => .seven
| 'L' => .L
| 'J' => .J
| c => panic! s!"malformed input: {c}"

def toChar : Shape → Char
| .unknown => '.'
| .blocked => '#'
| .pipe => '|'
| .hyphen => '-'
| .F => 'F'
| .seven => '7'
| .L => 'L'
| .J => 'J'

def toCost : Shape → Nat
| .unknown => 0
| .blocked => 0
| .pipe => 2
| .hyphen => 3
| .F => 5
| .seven => 7
| .L => 11
| .J => 13

def mustConnectUp (neighbor : Shape) : Bool :=
  match neighbor with
  | .pipe | .seven | .F => true
  | _ => false

def mustConnectDown (neighbor : Shape) : Bool :=
  match neighbor with
  | .pipe | .L | .J => true
  | _ => false

def mustConnectLeft (neighbor : Shape) : Bool :=
  match neighbor with
  | .hyphen | .F | .L => true
  | _ => false

def mustConnectRight (neighbor : Shape) : Bool :=
  match neighbor with
  | .hyphen | .seven | .J => true
  | _ => false

def canConnectUp (neighbor : Shape) : Bool :=
  match neighbor with
  | .unknown => true
  | _ => mustConnectUp neighbor

def canConnectDown (neighbor : Shape) : Bool :=
  match neighbor with
  | .unknown => true
  | _ => mustConnectDown neighbor

def canConnectLeft (neighbor : Shape) : Bool :=
  match neighbor with
  | .unknown => true
  | _ => mustConnectLeft neighbor

def canConnectRight (neighbor : Shape) : Bool :=
  match neighbor with
  | .unknown => true
  | _ => mustConnectRight neighbor

structure Trace where
  knownNeighbors : Nat
  shape : Shape
  coord : Point
deriving Repr, Inhabited, Ord, BEq

structure Neighbors where
  up? : Option Point
  down? : Option Point
  left? : Option Point
  right? : Option Point
deriving Repr

def Neighbors.toList (n : Neighbors) :=
  [n.up?, n.down?, n.left?, n.right?]

abbrev Board := Std.HashMap Point Trace
abbrev Queue := Std.TreeSet Trace

def Board.toString (board : Board) : String :=
  let N := Nat.sqrt board.size
  String.intercalate "\n" <|
    (List.range N).map λ row =>
      String.ofList <| (List.range N).map λ col =>
        match board[(⟨row, col⟩ : Point)]? with
        | some t => toChar t.shape
        | none => ' '

instance : ToString Board := ⟨Board.toString⟩

def print (board : Board) : IO Unit :=
  IO.println board

def parse (input : String) : List Trace :=
  input.splitOn "\n" |>.zipIdx |>.map (λ (line, row) =>
      line.toList.zipIdx |>.map λ (c, col) =>
        Trace.mk 0 (toShape c) ⟨row, col⟩)
  |>.flatten

-- Thank goodness Board is square.
def getNeighbors (t : Trace) (board : Board) : Neighbors :=
  let N := Nat.sqrt board.size
  let p := t.coord
  ⟨ p.up, p.down N, p.left, p.right N ⟩

def updateTraces (traces : List Trace) (board : Board) : List Trace :=
  match traces with
  | [] => []
  | t :: rest =>
    let knownNeighbors := getNeighbors t board |>.toList |>.filterMap (· >>= (board[·]?)) |>.filter (·.shape != .unknown) |>.length
    { t with knownNeighbors := knownNeighbors } :: updateTraces rest board

def calcCost (board : Board) : Nat :=
  -- dbg_trace s!"{board}"
  board.toList.map (λ (⟨row, col⟩, trace) =>
    let printingCost := (toCost trace.shape) * (1 + row + 1000 * col)
    -- dbg_trace s!"({row}, {col}) ({toChar trace.shape}) cost: ({toCost trace.shape}) * {((1 + row + 1000 * col))} = {printingCost}"
    printingCost) |>.sum

def resolveShape? (up down left right : Bool) : Option Shape :=
  match up, down, left, right with
  | true, true, false, false => some Shape.pipe -- up, down
  | false, false, true, true => some Shape.hyphen -- left, right
  | false, true, false, true => some Shape.F -- down, right
  | false, true, true, false => some Shape.seven -- down, left
  | true, false, false, true => some Shape.L -- up, right
  | true, false, true, false => some Shape.J -- up, left
  | _, _, _, _ => none

def incrementNeighbor (board : Board) (neighbor : Option Point) : Board :=
  match neighbor with
  | none => board
  | some p =>
    let trace := board[p]!
    board.insert p { trace with knownNeighbors := trace.knownNeighbors + 1 }

def resolve? (t : Trace) (board : Board) : Option Board :=
  let neighbors := getNeighbors t board

  let mustUp := neighbors.up?.isSome && mustConnectUp board[neighbors.up?.get!]!.shape
  let mustDown := neighbors.down?.isSome && mustConnectDown board[neighbors.down?.get!]!.shape
  let mustLeft := neighbors.left?.isSome && mustConnectLeft board[neighbors.left?.get!]!.shape
  let mustRight := neighbors.right?.isSome && mustConnectRight board[neighbors.right?.get!]!.shape


  match resolveShape? mustUp mustDown mustLeft mustRight with
  | none =>
    let couldUp := neighbors.up?.isSome && canConnectUp board[neighbors.up?.get!]!.shape
    let couldDown := neighbors.down?.isSome && canConnectDown board[neighbors.down?.get!]!.shape
    let couldLeft := neighbors.left?.isSome && canConnectLeft board[neighbors.left?.get!]!.shape
    let couldRight := neighbors.right?.isSome && canConnectRight board[neighbors.right?.get!]!.shape

    match resolveShape? couldUp couldDown couldLeft couldRight with
    | none => none
    | some s =>
      let t' := { t with shape := s }
      let board' := board.insert t'.coord t'
      some (neighbors.toList |>.foldl incrementNeighbor board')

  | some s =>
    let t' := { t with shape := s }
    let board' := board.insert t'.coord t'
    some (neighbors.toList |>.foldl incrementNeighbor board')

partial def solve (traces : Queue) (board : Board) (tried : List Trace) (progress : Bool) : Nat :=
  if traces.isEmpty then
    if tried.isEmpty || !progress then
      calcCost board
    else
      solve (.ofList tried) board [] false
  else
    let trace := traces.max!
    let traces' := traces.erase trace
    match resolve? trace board with
    | none => solve traces' board (tried ++ [trace]) progress
    | some board' => solve traces' board' tried true

def part1 (traces : List Trace) : Nat :=
  let board : Board := traces.foldl (init := {}) λ acc t => acc.insert t.coord t
  let unknownTraces := traces.filter (·.shape == .unknown)
  let traces' := updateTraces unknownTraces board
  -- dbg_trace s!"{repr traces'}"
  solve (.ofList traces') board [] false

end Day09

def main : IO Unit := do
  IO.println s!"{Day09.part1 (Day09.parse input_sample)}"

#eval Day09.part1 (Day09.parse input_sample)
#eval Day09.part1 (Day09.parse input_sample_big)
#eval Day09.part1 (Day09.parse input)
