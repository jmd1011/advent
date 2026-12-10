import Std.Data.HashMap
import Std.Data.HashSet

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
  deriving Repr, BEq, Hashable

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

def parseRegion (input : String) : Region :=
  let board := input.splitOn "\n" |>.zipIdx |>.flatMap (λ (line, row) =>
        line.toList.zipIdx |>.map λ (c, col) =>
          (⟨row, col⟩, .ofChar c))

  let nRows := board.map (λ (⟨row, _⟩, _) => row) |>.max? |>.getD 0
  let nCols := board.map (λ (⟨_, col⟩, _) => col) |>.max? |>.getD 0

  { nRows := nRows + 1, nCols := nCols + 1, board := .ofList board }

def parse (input : String) : List Region :=
  let regions := input.splitOn "\n\n" |>.map parseRegion
  regions

partial def solveMaze (cur : Point) (region : Region) (seen : Std.HashSet Point) : Option Nat :=
  match region.board[cur]! with
  | .shelter => some 0
  | _ =>
    let neighbors := region.neighbors cur |>.filter λ p =>
      p ∉ seen && region.board[p]! != .wall

    (neighbors.findSome? λ p' => solveMaze p' region (seen.insert p')).map (1 + ·)

def solveRegion (region : Region) : Nat :=
  let robots := region.board.toList.filterMap (λ (point, tile) =>
    if tile == .robot then some point else none)

  robots.foldl (init := 0) λ acc robot =>
    acc + (solveMaze robot region {robot}).get!

def part1 (regions : List Region) : Nat :=
  regions.foldl (init := 1) (· * solveRegion ·)

end Day10

-- #eval Day10.parse input_sample
-- #eval Day10.part1 (Day10.parse input_sample)
-- #eval Day10.part1 (Day10.parse input)

#guard Day10.part1 (Day10.parse input_sample) == 48384
#guard Day10.part1 (Day10.parse input) == 27845836800
