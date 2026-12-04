import Std.Data.Iterators

open Std.Iterators

def input : String := include_str "../../../input/day04"
def input_sample : String := include_str "../../../input/day04_sample"
def input_sample2 : String := include_str "../../../input/day04_sample2"

namespace Day04

abbrev Seq : Type := List Char

def parse (input : String) : List Seq :=
  input.splitOn "\n" |>.map (·.trimAscii.toString) |>.map (·.toList)


def isValid (pattern target : Seq) (pos : Fin pattern.length) : Bool :=
  have : NeZero pattern.length := ⟨Nat.ne_of_gt pos.pos⟩

  match target with
  | [] => true
  | '?' :: ts => isValid pattern ts (pos + 1)
  | t :: ts =>
    if pattern[pos] == '?' then
      isValid (pattern.set pos t) ts ((pos + 1).cast (by simp))
    else
      t == pattern[pos] && isValid pattern ts (pos + 1)

partial def doWork (pattern target : Seq) (pos : Fin target.length) : Nat :=
  have : NeZero target.length := ⟨Nat.ne_of_gt pos.pos⟩
  if pattern.length == target.length then
    pattern.length
  else
    let t := target[pos]
    if isValid (t :: pattern.reverse).reverse target ⟨0, by simp⟩ then
      pattern.length + 1
    else
      doWork (t :: pattern.reverse).reverse target (pos + 1)

def part1 (seqs : List Seq) : Nat :=
  seqs.map (λ s => if h : 0 < s.length then doWork [] s ⟨0, h⟩ else 0) |>.sum

def part2 (seqs : List Seq) : Nat :=
  part1 [seqs.foldl (· ++ ·) []]

end Day04

def main : IO Unit := do
  IO.println s!""

#guard Day04.part1 (Day04.parse "rgbrgbrgbr") == 3
#guard Day04.part1 (Day04.parse "?rv") == 2
#guard Day04.part1 (Day04.parse "o??v???y") == 5
#guard Day04.part1 (Day04.parse "??bg?v??") == 4
#guard Day04.part1 (Day04.parse "??b?????") == 1
#guard Day04.part1 (Day04.parse "???") == 1

#guard Day04.part1 (Day04.parse input_sample) == 16
#guard Day04.part1 (Day04.parse input) == 7897

#guard Day04.part2 (Day04.parse input_sample2) == 16
#guard Day04.part2 (Day04.parse input) == 1589


