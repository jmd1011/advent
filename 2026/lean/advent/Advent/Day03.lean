import Std.Data.HashSet

def input := include_str "../../../input/day03"
def input_sample := include_str "../../../input/day03_sample"

namespace Day03

abbrev Tree : Type := Nat × Nat

def parse (input : String) : List Tree :=
    input.splitOn "\n" |>.zipIdx.flatMap
      λ (line, row) => (line.toList.zipIdx.filterMap
        λ (c, col) => if c = '#' then some (row, col) else none)

def checkTrees (t t' : Tree) (trees : Std.HashSet Tree) : Bool :=
  let Δy := t'.1 - t.1
  let Δx := t'.2 - t.2
  let t'' := (t.1 + Δx, t.2 - Δy)
  let t''':= (t'.1 + Δx, t'.2 - Δy)
  Δy ≤ t.2 && Δy ≤ t'.2 && trees.contains t'' && trees.contains t'''

def possibleCorners (f : Tree → Tree → Bool) (tree : Tree) (trees : List Tree) : List Tree :=
  trees.filter (f tree ·)

def solve (f : Tree → Tree → Bool) (trees : List Tree) : Nat :=
  let treeSet := Std.HashSet.ofList trees
  trees.map (λ t => possibleCorners f t trees |>.countP (checkTrees t · treeSet)) |>.sum

def part1 (trees : List Tree) : Nat :=
  solve (fun t t' => t'.1 == t.1 && t'.2 > t.2) trees

def part2 (trees : List Tree) : Nat :=
  solve (λ t t' => t'.1 ≥ t.1 && t'.2 > t.2) trees

end Day03

def main : IO Unit := do
  let trees := Day03.parse input
  IO.println s!"{Day03.part1 trees}"
  IO.println s!"{Day03.part2 trees}"

#guard Day03.part1 (Day03.parse input_sample) == 30
#guard Day03.part2 (Day03.parse input_sample) == 50
#guard Day03.part1 (Day03.parse input) == 331
#guard Day03.part2 (Day03.parse input) == 1369
