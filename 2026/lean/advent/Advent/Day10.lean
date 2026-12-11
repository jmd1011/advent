import Std.Data.HashMap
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

def Point.step (p : Point) : Dir → Option Point
  | .up => if p.row == 0 then none else some ⟨p.row - 1, p.col⟩
  | .down => some ⟨p.row + 1, p.col⟩
  | .left => if p.col == 0 then none else some ⟨p.row, p.col - 1⟩
  | .right => some ⟨p.row, p.col + 1⟩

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

def Tile.toChar : Tile → Char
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

def Region.move (region : Region) (p : Point) (dir : Dir) : Point :=
  match p.step dir with
  | some p' => if region.board[p']?.any (· != .wall) then p' else p
  | none => p

def Region.freeNeighbors (region : Region) (p : Point) : List Point :=
  Dir.all.map (region.move p) |>.filter (· != p)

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

def Region.stepsLeft (region : Region) (robots : List Point) : Nat :=
  robots.map (region.steps[·]!) |>.max? |>.getD 0

def parseRegion (input : String) : Region :=
  let lines := input.splitOn "\n"
  let board := lines.zipIdx |>.flatMap (λ (line, row) =>
    line.toList.zipIdx |>.map λ (c, col) =>
      (⟨row, col⟩, .ofChar c))

  let region : Region := {
    nRows := lines.length,
    nCols := (lines.map (·.length)).max?.getD 0,
    board := .ofList board,
    steps := {}
  }

  region.calcSteps

def parse (input : String) : List Region :=
  input.splitOn "\n\n" |>.map parseRegion

def solveAll (region : Region) : Nat :=
  Util.astar
    region.allMoves
    (·.all (region.board[·]! == Tile.shelter))
    region.stepsLeft
    region.robots
    |>.get!

def solveEach (region : Region) : Nat :=
  region.robots.map (region.steps[·]!) |>.sum

def part1 (regions : List Region) : Nat :=
  regions.foldl (init := 1) (· * solveEach ·)

def part2 (regions : List Region) : Nat :=
  regions.foldl (init := 1) (· * solveAll ·)

end Day10

def main : IO Unit := do
  IO.println s!"{Day10.part1 (Day10.parse input)}"
  IO.println s!"{Day10.part2 (Day10.parse input)}"

-- #eval Day10.parse input_sample
-- #eval Day10.part1 (Day10.parse input_sample)
-- #eval Day10.part2 (Day10.parse input_sample)
-- #eval Day10.part2 (Day10.parse input)

#guard Day10.part1 (Day10.parse input_sample) == 48384
-- #guard Day10.part1 (Day10.parse input) == 27845836800
#guard Day10.part2 (Day10.parse input_sample) == 11424
-- #guard Day10.part2 (Day10.parse input) == 684968400

