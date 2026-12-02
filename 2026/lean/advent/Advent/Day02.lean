import Std.Data.HashMap

def input : String := include_str "../../../input/day02"

namespace Day02

def indices : Std.HashMap Char Nat := {
  ('r', 0),
  ('o', 1),
  ('y', 2),
  ('g', 3),
  ('b', 4),
  ('v', 5)
}

def parse (input : String) : List Char :=
  input.trimAscii.toString.toList

def calcHops (cur target: Nat) : Nat :=
  if target ≤ cur then
    6 - cur + target
  else
    target - cur

def solve (steps : List Char) : Nat :=
  steps.foldl
    (λ (cur, acc) step => (step, acc + (calcHops indices[cur]! indices[step]!)))
    ('r', 0)
  |>.2

def part1 (steps : List Char) : Nat := solve steps

def part2 (steps : List Char) : Nat :=
  solve (
    steps.mergeSort (λ c c' => indices[c]! ≤ indices[c']!)
    |>.partition (· = 'r')
    |> λ (rs, others) => rs ++ others.reverse)

end Day02

def main : IO Unit := do
  IO.println s!"{Day02.part1 (Day02.parse input)}"
  IO.println s!"{Day02.part2 (Day02.parse input)}"

#guard Day02.part1 (Day02.parse "roygbv") == 11
#guard Day02.part1 (Day02.parse "vbgyor") == 30
#guard Day02.part1 (Day02.parse "vvvvvv") == 35

#guard Day02.part2 (Day02.parse "rybryb") == 32
#guard Day02.part2 (Day02.parse "vrvbvg") == 33
#guard Day02.part2 (Day02.parse "groovyyoyo") == 55
#guard Day02.part2 (Day02.parse "roygbvroygbvroygbv") == 103

#guard Day02.part1 (Day02.parse input) == 3228
#guard Day02.part2 (Day02.parse input) == 5443
