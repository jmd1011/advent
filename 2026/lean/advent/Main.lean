import Advent

def spaceBetween (before : String) (after : String) : String :=
  String.append before (String.append " " after)

def main : IO Unit :=
  IO.println s!"Hello, {hello}!"

def joinStringWith (joiner : String) (second : String) (third : String) : String :=
  String.append second (String.append joiner third)

#eval joinStringWith ", " "one" "and another"
#check joinStringWith ": "

abbrev NaturalNumber : Type := Nat
def thirtyEight : NaturalNumber := 38

structure Point where
  x : Float
  y : Float

#eval Point.mk 1 2

structure RectangularPrism where
  h : Float
  w : Float
  d : Float

def volume (rp : RectangularPrism) : Float :=
  rp.h * rp.w * rp.d

def isZero (n : Nat) : Bool :=
  match n with
  | Nat.zero => true
  | Nat.succ _ => false

#eval isZero 5

def pred (n : Nat) : Nat :=
  match n with
  | 0 => 0
  | Nat.succ k => k

#eval pred 5

structure Point1 (α : Type) where
  x : α
  y : α
#check Point1.mk 1 2

def primesUnder10 : List Nat := [2, 3, 5, 7]

def length {α : Type} (xs : List α) : Nat :=
  match xs with
  | [] => 0
  | _ :: ys => 1 + length ys

#eval length [1, 2, 3]

#check List.length

def fives : Prod String Int := { fst := "five", snd := 5 }

def test : String × Int := { fst := "1", snd := 3 }

theorem and_commutative (p q : Prop) : p ∧ q → q ∧ p :=
  fun hpq : p ∧ q =>
  have hp : p := And.left hpq
  have hq : q := And.right hpq
  show q ∧ p from And.intro hq hp
