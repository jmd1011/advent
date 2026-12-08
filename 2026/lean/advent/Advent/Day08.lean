def input := include_str "../../../input/day08"
def input_sample := include_str "../../../input/day08_sample"

namespace Day08

structure Password where
  seed : String
  pStart : Nat
  pLength : Nat

def parse (input : String) : Option Password := do
  let values ← (input.splitOn "\n").mapM (λ line => (line.splitOn ": ")[1]?)
  match values with
  | [seed, pStart, pLength] => return ⟨seed, ← pStart.toNat?, ← pLength.toNat?⟩
  | _ => none

-- Every sequence after `n` steps is n + triangle (n - 1). We can calculate this
-- recursively, or it folds down to `n * (n + 1) / 2`
def triangle (n : Nat) : Nat := n * (n + 1) / 2
def triangle' (n : Nat) : Nat :=
  match n with
  | 0 => 0
  | .succ n' => n + triangle' n'

theorem two_mul_triangle (n : Nat) : 2 * triangle' n = n * (n + 1) :=
  by
    intros
    induction n with
    | zero =>
      rw [triangle']
    | succ n' ih =>
      rw [triangle']
      grind

theorem triangle_is_triangle' (n : Nat) : triangle' n = triangle n :=
  by
    intros
    have h : 2 * triangle' n = n * (n + 1) := by simp [two_mul_triangle]
    rw [triangle]
    grind

-- Chunks are built following triangle numbers, so if we want to know which
-- chunk some position `i` is in, we do the inverse:
-- `n^2 + n - 2(i - seed.len)`...which is -- just the quadratic formula! We can
-- simplify that, though, because a=b=1, so with c = -2(i - seed.len) we get
-- (-1 +/- Nat.sqrt (1 - 4(-2(i - seed.len)))) / 2. We know we want the positive
-- root, so that's ((Nat.sqrt (1 + 8(i - seed.len)) - 1) / 2).
def quadFormula (posMinusLen : Nat) : Nat :=
  (Nat.sqrt (1 + 8 * posMinusLen) - 1) / 2

partial def algo (password : Password) (n : Nat) : String :=
  if password.seed.length ≥ (password.pStart + password.pLength) then
    password.seed.drop (password.pStart - 1) |>.take password.pLength |>.toString
  else
    let chars := password.seed.toList
    let nSeed := password.seed ++ String.ofList (chars.drop (n - 1) |>.take n |>.reverse)
    algo { password with seed := nSeed } (n + 1)

partial def charAtPos (pos : Nat) (password : Password) : String :=
  if pos ≤ password.seed.length then
    (password.seed.drop (pos - 1) |>.take 1).toString
  else
    let posMinusLen := pos - password.seed.length
    let containingChunk := quadFormula posMinusLen
    let lenOfStringWithCurrentChunk := triangle containingChunk

    -- pos is either the last letter in containingChunk or it belongs to the
    -- next chunk.
    if lenOfStringWithCurrentChunk == posMinusLen then
      charAtPos containingChunk password
    else
      charAtPos (triangle (containingChunk + 1) + containingChunk + 1 - posMinusLen) password

def solve (password : Password) : String :=
  List.range password.pLength |>.map (λ pos => charAtPos (password.pStart + pos) password) |>.foldl (· ++ ·) ""


def part1 (password : Option Password) : String :=
  match password with
  | none => "FAIL"
  | some p => algo p 1

def part2 (password : Option Password) : String :=
  match password with
  | none => "FAIL"
  | some p => solve { p with pStart := p.pStart + 100000000000000 }

end Day08

def main : IO Unit := do
  IO.println s!"{Day08.part1 (Day08.parse input)}"
  IO.println s!"{Day08.part2 (Day08.parse input)}"

#guard Day08.part1 (Day08.parse input_sample) == "dceacbed"
#guard Day08.part1 (Day08.parse input) == "vvbgdvckbqrdkvcq"

#guard Day08.part2 (Day08.parse input_sample) == "edebcaac"
#guard Day08.part2 (Day08.parse input) == "cqrkdgbvdgbvcqqb"
