import Std.Data.HashMap
import Std.Data.HashSet
import Std.Data.TreeSet

def input_sample := include_str "../../../input/day09_sample"
def input_sample_big := include_str "../../../input/day09_sample_big"
def input := include_str "../../../input/day09"
def input_tiny := include_str "../../../input/day09_tiny"

namespace Day09

inductive Dir where
  | up | down | left | right
deriving Repr, BEq

def Dir.opposite (d : Dir) : Dir :=
  match d with
  | .up => .down
  | .down => .up
  | .left => .right
  | .right => .left

def Dir.all : List Dir := [.up, .down, .left, .right]

structure Point where
  row : Nat
  col : Nat
deriving Repr, Inhabited, Ord, BEq, Hashable, Hashable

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
deriving Repr, Inhabited, Ord, BEq, Hashable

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
  | .unknown | .blocked => 0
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

def Shape.otherEnd (s : Shape) (cameFrom : Dir) : Option Dir :=
  if s.connects cameFrom then
    Dir.all.find? λ d => d != cameFrom && s.connects d
  else
    none

structure Trace where
  knownNeighbors : Nat
  shape : Shape
  point : Point
deriving Repr, Inhabited, Ord, BEq, Hashable

-- Board is square.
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

instance : ToString Board := ⟨ Board.toString ⟩

def Board.neighbors (board : Board) (p : Point) : List Trace :=
  Dir.all.filterMap λ dir =>
    p.step board.side dir >>= (board[·]?)

def Board.neighbor (board : Board) (p : Point) (d : Dir) : Option Trace := do
  let neighbor ← p.step board.side d
  let trace ← board[neighbor]?
  return trace

def Board.neighborShape (board : Board) (p : Point) (d : Dir) : Option Shape := do
  let neighbor ← board.neighbor p d
  let nShape ← neighbor.shape
  return nShape

partial def Board.follow' (board : Board) (p : Point) (d : Dir) (seen : Std.HashSet Point) : Option Point := do
  if p ∈ seen then none -- we've hit a cycle somehow

  let neighbor ← board.neighbor p d
  if neighbor.shape == .unknown then
    return neighbor.point
  else
    let nDir ← neighbor.shape.otherEnd d.opposite
    board.follow' neighbor.point nDir (seen.insert p)

def Board.follow (board : Board) (p : Point) (d : Dir) := board.follow' p d {}

def Board.unknowns (board : Board) :=
  board.toList.filterMap λ (_, t) => if t.shape == .unknown then some t else none

def parse (input : String) : List Trace :=
  input.splitOn "\n" |>.zipIdx |>.flatMap (λ (line, row) =>
      line.toList.zipIdx |>.map λ (c, col) =>
        { knownNeighbors := 0, shape := (.ofChar c), point := ⟨row, col⟩ })

def updateTraces (traces : List Trace) (board : Board) : List Trace :=
  traces.map λ t =>
    {
      t with knownNeighbors :=
        board.neighbors t.point |>.countP (·.shape != .unknown)
    }

def calcCost (board : Board) : Nat :=
  board.fold (init := 0)
    λ acc ⟨row, col⟩ trace =>
      acc + trace.shape.toCost * (1 + row + 1000 * col)

def resolveShape?' (d d' : Dir) : Option Shape :=
  match d, d' with
  | .up, .down | .down, .up => some Shape.pipe
  | .left, .right | .right, .left => some Shape.hyphen
  | .down, .right | .right, .down => some Shape.F
  | .down, .left | .left, .down => some Shape.seven
  | .up, .right | .right, .up => some Shape.L
  | .up, .left | .left, .up => some Shape.J
  | _, _ => none

def resolveShape? (up down left right : Bool) : Option Shape :=
  match up, down, left, right with
  | true, true, false, false => some Shape.pipe -- up, down
  | false, false, true, true => some Shape.hyphen -- left, right
  | false, true, false, true => some Shape.F -- down, right
  | false, true, true, false => some Shape.seven -- down, left
  | true, false, false, true => some Shape.L -- up, right
  | true, false, true, false => some Shape.J -- up, left
  | _, _, _, _ => none

def possibleShapes (up down left right : Bool) : List Shape :=
  [
    resolveShape? up down false false,
    resolveShape? up false left false,
    resolveShape? up false false right,
    resolveShape? false down left false,
    resolveShape? false down false right,
    resolveShape? false false left right
  ].filterMap (·)

def resolve? (p : Point) (board : Board) : Option Shape :=
  let up := board.neighborShape p .up
  let down := board.neighborShape p .down
  let left := board.neighborShape p .left
  let right := board.neighborShape p .right
  let must (s : Option Shape) (d : Dir) := s.any (·.connects d.opposite)
  let could (s : Option Shape) (d : Dir) := s.any λ s => s == .unknown || s.connects d.opposite
  resolveShape? (must up .up) (must down .down) (must left .left) (must right .right)
    <|> resolveShape? (could up .up) (could down .down) (could left .left) (could right .right)

partial def solve (queue : Queue) (board : Board) (tried : List Trace) : Board :=
  match queue.max? with
  | none => board
  | some trace =>
    let queue := queue.erase trace
    match resolve? trace.point board with
    | none => solve queue board (trace :: tried)
    | some shape =>
      let board : Board := board.insert trace.point { trace with shape := shape }

      -- Update all unresolved neighbors.
      let stale := board.neighbors trace.point |>.filter (·.shape == .unknown)
      let fresh := stale.map λ n => {n with knownNeighbors := n.knownNeighbors + 1}

      -- Update the queue, tried, and the board.
      let queue := stale.foldl (·.erase ·) queue
      let queue := queue.insertMany fresh
      let tried := stale.foldl (·.erase ·) tried
      let board := fresh.foldl (λ acc n => acc.insert n.point n) board
      solve queue board tried

def loopResolve? (trace : Trace) (board : Board) : Option Shape := do
  let p := trace.point
  let mustDir ← Dir.all.find? λ dir =>
    (board.neighborShape p dir).any (·.connects dir.opposite)
  let otherEnd ← board.follow p mustDir
  let validNeighbors := Dir.all.erase mustDir |>.filter λ dir =>
    (board.neighbor p dir).any λ trace' =>
      trace'.shape == .unknown && trace'.point != otherEnd
  match validNeighbors with
  | [dir] => resolveShape?' mustDir dir
  | _ => none

partial def solve'' (board : Board) : Board :=
  let board := solve (.ofList board.unknowns) board []
  let resolved := board.unknowns.filterMap (λ t =>
    (loopResolve? t board).map (λ shape => { t with shape := shape })
  )
  if resolved.isEmpty then
    board
  else solve'' (resolved.foldl (init := board) λ acc t => acc.insert t.point t)

def part1 (traces : List Trace) : Nat :=
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  let traces := updateTraces traces board
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  let board := solve (.ofList (traces.filter (·.shape == .unknown))) board []
  calcCost board

def part2 (traces : List Trace) : Nat :=
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  let traces := updateTraces traces board
  let board : Board := .ofList (traces.map λ trace => (trace.point, trace))
  let board := solve'' board
  calcCost board

end Day09

def main : IO Unit := do
  IO.println s!"{Day09.part1 (Day09.parse input)}"
  IO.println s!"{Day09.part2 (Day09.parse input)}"

#guard Day09.part1 (Day09.parse input_sample) == 290521
#guard Day09.part1 (Day09.parse input_sample_big) == 1853455
#guard Day09.part1 (Day09.parse input) == 8008943636

#guard Day09.part2 (Day09.parse input_sample) == 662985
#guard Day09.part2 (Day09.parse input_sample_big) == 2663193
#guard Day09.part2 (Day09.parse input) == 8781517763
