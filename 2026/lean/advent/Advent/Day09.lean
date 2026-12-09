import Std.Data.HashMap
import Std.Data.TreeSet

def input_sample := include_str "../../../input/day09_sample"
def input_sample_big := include_str "../../../input/day09_sample_big"
def input := include_str "../../../input/day09"

namespace Day09

inductive Dir where
  | up | down | left | right

def Dir.opposite (d : Dir) : Dir :=
  match d with
  | .up => .down
  | .down => .up
  | .left => .right
  | .right => .left

structure Point where
  row : Nat
  col : Nat
deriving Repr, Inhabited, Ord, BEq, Hashable

def Point.step (p : Point) (N : Nat) : Dir → Option Point
  | .up => if p.row == 0 then none else some ⟨p.row - 1, p.col⟩
  | .down => if p.row + 1 ≥ N then none else some ⟨p.row + 1, p.col⟩
  | .left => if p.col == 0 then none else some ⟨p.row, p.col - 1⟩
  | .right => if p.col + 1 ≥ N then none else some ⟨p.row, p.col + 1⟩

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

def Shape.ofChar : Char → Shape
| '.' => .unknown
| '#' => .blocked
| '|' => .pipe
| '-' => .hyphen
| 'F' => .F
| '7' => .seven
| 'L' => .L
| 'J' => .J
| c => panic! s!"malformed input: {c}"

def Shape.toChar : Shape → Char
| .unknown => '.'
| .blocked => '#'
| .pipe => '|'
| .hyphen => '-'
| .F => 'F'
| .seven => '7'
| .L => 'L'
| .J => 'J'

def Shape.toCost : Shape → Nat
| .unknown => 0
| .blocked => 0
| .pipe => 2
| .hyphen => 3
| .F => 5
| .seven => 7
| .L => 11
| .J => 13

def Shape.connects : Shape → Dir → Bool
| .pipe, .up | .pipe, .down => true
| .hyphen, .left | .hyphen, .right => true
| .F, .down | .F, .right => true
| .seven, .down | .seven, .left => true
| .L, .up | .L, .right => true
| .J, .up | .J, .left => true
| _, _ => false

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
  point : Point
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

def Board.side (board : Board) : Nat :=
  Nat.sqrt board.size

def Board.toString (board : Board) : String :=
  String.intercalate "\n" <|
    (List.range board.side).map λ row =>
      String.ofList <| (List.range board.side).map λ col =>
        match board[(⟨row, col⟩ : Point)]? with
        | some t => t.shape.toChar
        | none => ' '

def Board.neighbors (board : Board) (p : Point) : List Trace :=
  [Dir.up, .down, .left, .right].filterMap λ dir => p.step board.side dir >>= (board[·]?)

instance : ToString Board := ⟨Board.toString⟩

def Board.neighborShape (board : Board) (p : Point) (d : Dir) : Option Shape := do
  let neighbor ← p.step board.side d
  let trace ← board[neighbor]?
  return trace.shape

def parse (input : String) : List Trace :=
  input.splitOn "\n" |>.zipIdx |>.flatMap (λ (line, row) =>
      line.toList.zipIdx |>.map λ (c, col) =>
        Trace.mk 0 (.ofChar c) ⟨row, col⟩)

-- Thank goodness Board is square.
def getNeighbors (t : Trace) (board : Board) : Neighbors :=
  let N := board.side
  let p := t.point
  ⟨ p.step N .up, p.step N .down, p.step N .left, p.step N .right ⟩

def getValidNeighbors (t : Trace) (board : Board) : List Trace :=
  getNeighbors t board |>.toList |>.filterMap (· >>= (board[·]?))

def updateTraces (traces : List Trace) (board : Board) : List Trace :=
  traces.map λ t =>
    let knownNeighbors := getValidNeighbors t board
      |>.filter (·.shape != .unknown)
      |>.length
    { t with knownNeighbors := knownNeighbors }

def calcCost (board : Board) : Nat :=
  -- dbg_trace s!"{board}"
  board.toList.foldl (init := 0)
    (λ acc (⟨row, col⟩, trace) =>
      acc + trace.shape.toCost * (1 + row + 1000 * col))

def resolveShape? (up down left right : Bool) : Option Shape :=
  match up, down, left, right with
  | true, true, false, false => some Shape.pipe -- up, down
  | false, false, true, true => some Shape.hyphen -- left, right
  | false, true, false, true => some Shape.F -- down, right
  | false, true, true, false => some Shape.seven -- down, left
  | true, false, false, true => some Shape.L -- up, right
  | true, false, true, false => some Shape.J -- up, left
  | _, _, _, _ => none

def resolve? (p : Point) (board : Board) : Option Shape :=
  let up := board.neighborShape p .up
  let down := board.neighborShape p .down
  let left := board.neighborShape p .left
  let right := board.neighborShape p .right
  let must (s : Option Shape) (d : Dir) := s.any (·.connects d.opposite)
  let could (s : Option Shape) (d : Dir) := s.any λ s => s == .unknown || s.connects d.opposite
  resolveShape? (must up .up) (must down .down) (must left .left) (must right .right)
    <|> resolveShape? (could up .up) (could down .down) (could left .left) (could right .right)

partial def solve (traces : Queue) (board : Board) (tried : List Trace) (progress : Bool) : Nat :=
  match traces.max? with
  | none =>
    if tried.isEmpty || !progress then
      calcCost board
    else
      solve (.ofList tried) board [] false
  | some trace =>
    let traces := traces.erase trace
    match resolve? trace.point board with
    | none => solve traces board (trace :: tried) progress
    | some shape =>
      let board : Board := board.insert trace.point { trace with shape := shape }

      -- Update all unresolved neighbors.
      let validNeighbors := board.neighbors trace.point |>.filter (·.shape == .unknown)
      let updatedNeighbors := validNeighbors.map λ n => {n with knownNeighbors := n.knownNeighbors + 1}

      -- Update the queue, tried, and the board.
      let traces := validNeighbors.foldl (·.erase ·) traces
      let traces := traces.insertMany updatedNeighbors
      let tried := validNeighbors.foldl (·.erase ·) tried
      let board := updatedNeighbors.foldl (λ acc n => acc.insert n.point n) board
      solve traces board tried true

def part1 (traces : List Trace) : Nat :=
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  let traces := updateTraces traces board
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  solve (.ofList (traces.filter (·.shape == .unknown))) board [] false

end Day09

def main : IO Unit := do
  IO.println s!"{Day09.part1 (Day09.parse input_sample)}"

#eval Day09.part1 (Day09.parse input_sample)
#eval Day09.part1 (Day09.parse input_sample_big)
#eval Day09.part1 (Day09.parse input)
