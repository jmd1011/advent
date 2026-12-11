import Std.Data.HashMap
import Std.Data.HashSet
import Advent.Util

def input_sample := include_str "../../../input/day10_sample"
def input := include_str "../../../input/day10"

namespace Day10

inductive Dir where
  | up | down | left | right
deriving Repr, BEq

def Dir.all : List Dir := [.up, .down, .left, .right]

structure Point where
  row : Nat
  col : Nat
  deriving Repr, BEq, Hashable, Ord

def Point.step (p : Point) (N : Nat) : Dir → Option Point
  | .up => if p.row == 0 then none else some ⟨p.row - 1, p.col⟩
  | .down => if p.row + 1 ≥ N then none else some ⟨p.row + 1, p.col⟩
  | .left => if p.col == 0 then none else some ⟨p.row, p.col - 1⟩
  | .right => if p.col + 1 ≥ N then none else some ⟨p.row, p.col + 1⟩

inductive Tile where
  | wall
  | free
  | shelter
  | robot
  deriving Repr, BEq, Inhabited

def Tile.ofChar : Char → Tile
  | '#' => .wall
  | '.' => .free
  | 'S' => .shelter
  | '@' => .robot
  | c => panic! s!"malformed input: {c}"

def Tile.toChar : Tile -> Char
  | .wall => '#'
  | .free => '.'
  | .shelter =>'S'
  | .robot => '@'

abbrev Board := Std.HashMap Point Tile

structure Region where
  nRows : Nat
  nCols : Nat
  board : Board
  steps : Std.HashMap Point Nat
  deriving Repr

def Region.toString (region : Region) : String :=
  String.intercalate "\n" <|
    (List.range region.nRows).map λ row =>
      String.ofList <| (List.range region.nCols).map λ col =>
        match region.board[(⟨row, col⟩ : Point)]? with
        | some t => t.toChar
        | none => ' '

instance : ToString Region := ⟨ Region.toString ⟩

def Region.edge (region : Region) (d : Dir) : Nat :=
  match d with
  | .up | .left => 0
  | .down => region.nRows
  | .right => region.nCols

def Region.neighbor (region : Region) (p : Point) (d : Dir) : Option Point := do
  p.step (region.edge d) d

def Region.neighbors (region : Region) (p : Point) : List Point :=
  Dir.all.filterMap (region.neighbor p)

def Region.freeNeighbors (region : Region) (p : Point) : List Point :=
  region.neighbors p |>.filter (region.board[·]! != .wall)

def Region.move (region : Region) (p : Point) (dir : Dir) : Point :=
  let boundary := match dir with
    | .up | .down => region.nRows
    | _ => region.nCols

  match p.step boundary dir with
  | none => p
  | some p' =>
    match region.board[p']! with
    | .wall => p
    | _ => p'

def Region.allMoves (region : Region) (ps : List Point) : List (List Point) :=
  Dir.all.map λ dir => ps.map (region.move · dir)

def Region.tilesOfType (region : Region) (tile : Tile) : List Point :=
  region.board.toList.filterMap λ (point, tile') =>
    if tile' == tile then some point else none

def Region.robots (region : Region) := region.tilesOfType .robot
def Region.shelters (region : Region) := region.tilesOfType .shelter

-- Calculate the number of steps from every point to its nearest shelter.
def Region.calcSteps (region : Region) : Region :=
  { region with steps := Util.distances region.freeNeighbors region.shelters }

def Region.slowestPath (region : Region) (robots : List Point) : Nat :=
  let estimates := robots.map (region.steps[·]!)
  let estimate := estimates.max? |>.getD 0
  estimate

def parseRegion (input : String) : Region :=
  let board := input.splitOn "\n" |>.zipIdx |>.flatMap (λ (line, row) =>
        line.toList.zipIdx |>.map λ (c, col) =>
          (⟨row, col⟩, .ofChar c))

  let nRows := board.map (λ (⟨row, _⟩, _) => row) |>.max? |>.getD 0
  let nCols := board.map (λ (⟨_, col⟩, _) => col) |>.max? |>.getD 0

  let region : Region := { nRows := nRows + 1, nCols := nCols + 1, board := .ofList board, steps := {} }
  region.calcSteps

def parse (input : String) : List Region :=
  input.splitOn "\n\n" |>.map parseRegion

structure Node where
  estimate : Nat
  cost : Nat
  state : List Point
  deriving Ord, BEq, Hashable

def Region.update (region : Region) (node : Node) : List Node :=
  region.allMoves node.state |>.map λ state =>
    ({ estimate := region.slowestPath state, cost := node.cost + 1, state := state })

def solveAllInRegion (region : Region) : Nat :=
  Util.astar
    region.allMoves
    (·.all (region.board[·]! == Tile.shelter))
    region.slowestPath
    region.robots
    |>.get!

def solveRegion (region : Region) : Nat :=
  region.robots.map (region.steps[·]!) |>.sum

def part1 (regions : List Region) : Nat :=
  regions.foldl (init := 1) (· * solveRegion ·)

def part2 (regions : List Region) : Nat :=
  regions.foldl (init := 1) (· * solveAllInRegion ·)

end Day10

-- #eval Day10.parse input_sample
#eval Day10.part1 (Day10.parse input_sample)
#eval Day10.part2 (Day10.parse input_sample)
#eval Day10.part2 (Day10.parse input)

#guard Day10.part1 (Day10.parse input_sample) == 48384
#guard Day10.part1 (Day10.parse input) == 27845836800
#guard Day10.part2 (Day10.parse input_sample) == 11424
#guard Day10.part2 (Day10.parse input) == 684968400

