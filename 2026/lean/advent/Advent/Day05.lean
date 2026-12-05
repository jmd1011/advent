import Std.Data.HashMap
import Std.Data.HashSet

def input_sample := include_str "../../../input/day05_sample"
def input := include_str "../../../input/day05"

namespace Day05

inductive Button : Type where
  | arrow (n m : Nat)
  | div (n : Nat)
  | num (n : Nat)
  | mul (n : Nat)
  | oct
  | bksp

instance : ToString Button where
  toString
    | .arrow n m => s!"{n}->{m}"
    | .div (n : Nat) => s!"/{n}"
    | .num (n : Nat) => s!"{n}"
    | .mul (n : Nat) => s!"*{n}"
    | .oct => s!"oct"
    | .bksp => "bksp"

def log8 (n : Nat) : Nat :=
  Nat.log2 n / 3

def calcOctal (n : Nat) : Nat :=
  String.ofList (Nat.toDigits 8 n)|>.toNat!

def pushButton (b : Button) (cur : Nat) :=
  match b with
  | .arrow n m => (s!"{cur}".replace (s!"{n}".take 1) s!"{m}").toNat!
  | .div n => cur / n
  | .num n => if cur == 0 then n else s!"{cur}{n}".toNat!
  | .mul n => cur * n
  | .oct => calcOctal cur
  | .bksp => cur / 10

def charToNat (c : Char) : Nat :=
  s!"{c}".toNat!

def parseButton (s : String) : Option Button :=
  match s.toList with
  | n :: '-' :: '>' :: m :: [] => some (.arrow (charToNat n) (charToNat m))
  | '/' :: n :: [] => some (.div (charToNat n))
  | n :: [] => some (.num (charToNat n))
  | '*' :: n :: [] => some (.mul (charToNat n))
  | 'o' :: 'c' :: 't' :: [] => some .oct
  | 'b' :: 'k' :: 's' :: 'p' :: [] => some (.bksp)
  | _ => none

def dropBrackets (s : String) : Option String := do
  let inner ← s.dropPrefix? "["
  let inner ← inner.dropSuffix? "]"
  return inner.toString

def parse (input : String) : List Button :=
  input.splitOn " " |>.filterMap dropBrackets |>.filterMap parseButton

def step (buttons : List Button) (keep : Nat → Bool) (curs : Std.HashSet Nat) : Std.HashSet Nat :=
  curs.fold (λ acc cur =>
    acc.insertMany ((buttons.map (pushButton · cur)).filter keep)) {0}

partial def explore (buttons : List Button) (curs seen : Std.HashSet Nat) : Nat :=
  let reachables := step buttons (λ n => n < 10000 && !seen.contains n) curs
  if reachables == {0} then 0 else reachables.toList.sum + explore buttons reachables (seen.insertMany reachables)

def part1 (buttons : List Button) : Nat :=
  let reachable := (List.range 3).foldl (λ acc _ => step buttons (λ _ => true) acc) {0}
  reachable.toList.sum

def part2 (buttons : List Button) : Nat :=
  explore buttons {0} {}

end Day05

def main : IO Unit := do
  IO.println s!"{Day05.part1 (Day05.parse input)}"
  IO.println s!"{Day05.part2 (Day05.parse input)}"

#guard Day05.part1 (Day05.parse input_sample) == 4268
#guard Day05.part1 (Day05.parse input) == 14502

#guard Day05.part2 (Day05.parse input_sample) == 35332647
#guard Day05.part2 (Day05.parse input) == 41934935
