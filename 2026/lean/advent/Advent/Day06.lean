import Std.Data.HashMap
import Std.Data.HashSet

def input_sample := include_str "../../../input/day06_sample"
def input_sample2 := include_str "../../../input/day06_sample2"
def input := include_str "../../../input/day06"

namespace Day06

abbrev Graph : Type := Std.HashMap Nat (Std.HashSet Nat)

def parse (input : String) : Graph :=
  let lines := input.splitOn "\n" |>.map (·.trimAscii.toString)|>.map (λ line =>
    let parts := line.splitOn "-"

    let key := parts.head!.toNat!
    let vs := parts.drop 1 |>.head!|>.splitOn "," |>.map (·.toNat!)
    (key, vs)
  )

  lines.foldl (λ acc (key, vs) =>
    let cur := acc.getD key {}
    let updated := cur.insertMany vs
    let nGraph := acc.insert key updated
    vs.foldl (λ acc' v =>
      let vCur := acc.getD v {}
      acc'.insert v (vCur.insert key)
    ) nGraph
  ) {}

-- Derp: Did a DFS first
def step (stepsLeft cur : Nat)
         (graph : Graph)
         (seen : Std.HashSet Nat) : Std.HashSet Nat :=
  match stepsLeft with
  | 0 => seen
  | Nat.succ stepsLeft' =>
    let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
    let nSeen := seen.insertMany neighbors
    neighbors.foldl (λ acc neighbor => step stepsLeft' neighbor graph acc) nSeen

partial def step' (graph : Graph)
          (seen : Std.HashSet Nat)
          (queue : List (Nat × Nat)) : Std.HashSet Nat :=
  match queue with
  | [] => seen
  | (cur, stepsLeft) :: rest => match stepsLeft with
    | 0 => seen
    | Nat.succ stepsLeft' =>
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      step' graph nSeen (rest ++ neighbors.map (·, stepsLeft'))

partial def Δsteps
            (graph : Graph)
            (seen : Std.HashSet Nat)
            (queue : List (Nat × Nat)) : Std.HashSet Nat :=
  match queue with
  | [] => ∅
  | (cur, stepsLeft) :: rest => match stepsLeft with
    | 0 => {cur} ∪ (Δsteps graph seen rest)
    | Nat.succ stepsLeft' =>
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      Δsteps graph nSeen (rest ++ neighbors.map (·, stepsLeft'))


partial def find (target : Nat)
         (graph : Graph)
         (seen : Std.HashSet Nat)
         (queue : List (Nat × Nat)) : Nat :=
  match queue with
  | [] => 0
  | (cur, stepsTaken) :: rest =>
    if cur == target then
      stepsTaken
    else
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      find target graph nSeen (rest ++ neighbors.map (·, stepsTaken + 1))

def getCorners (graph : Graph) : List Nat :=
  graph.filter (λ _ vs => vs.size == 2) |>.toList.map (·.1)

def part1 (graph : Graph) : Nat :=
  -- Get all 4 corners. Take size of graph - 1 and go that many steps from each
  -- corner. There will be 5 places that all 4 places can reach: the corners
  -- and the middle.
  let corners := getCorners graph
  let N := graph.size.sqrt - 1
  let test' := corners.map λ corner => step' graph {corner} [(corner, N)]

  let res := match test' with
  | [] => ∅
  | fst :: rest => rest.foldl (· ∩ ·) fst

  let test' := res.toList.filter (!corners.contains ·)
  test'.head!

def sortCorners (Δcorners : List (Nat × Nat)) : List (Nat × Nat) :=
  Δcorners.mergeSort λ (_, Δ1) (_, Δ2) => Δ1 ≤ Δ2

def calcΔ (Δ1 Δ2 N : Nat) := (Δ1 + Δ2 - N) / 2

def calculateCoord (origin adj1 adj2 : (Nat × Nat)) (graph : Graph) (light N : Nat) : (Nat × Nat) :=
  let Δorigin := find origin.1 graph {light} [(light, 0)]

  -- determine "x" distance (how far from origin<->adj1, so adj1 is top left)
  let Δadj1 := find adj1.1 graph {light} [(light, 0)]
  let Δx := calcΔ Δorigin Δadj1 N

  -- determine "y" distance (how far from origin<->adj2, so adj2 is bottom right)
  let Δadj2 := find adj2.1 graph {light} [(light, 0)]
  let Δy := calcΔ Δorigin Δadj2 N

  (Δx, Δy)

def fixAxis (l1 l2 : Int × Int) : (Int × Int) → (Int × Int) :=
  let (x1, _) := l1
  let (x2, _) := l2

  if Int.natAbs x1 == Int.natAbs x2 then
    λ (x, y) => (x, y)
  else
    λ (x, y) => (y, x)

def fix' (n n' : Int) : Int -> Int :=
  if Int.sign n == Int.sign n' then λ x => x else λ x => -x

def fixMagnitude (l1 l2 : Int × Int) : (Int × Int) -> (Int × Int) :=
  let (x1, y1) := l1
  let (x2, y2) := l2

  let xFixer := fix' x1 x2
  let yFixer := fix' y1 y2

  λ (x, y) => (xFixer x, yFixer y)

def part2 (graph : Graph) : String :=
  let corners := getCorners graph
  let Δ2s : Std.HashMap Nat Nat :=
    corners.foldl (λ acc corner => acc.insert corner (find corner graph {2} [(2, 0)])) {}

  let N := graph.size.sqrt - 1

  let sortedCorners := sortCorners Δ2s.toList

  let (origin, adj1, adj2) := (match sortedCorners with
    | [origin, adj1, adj2, _] => some (origin, adj1, adj2)
    | _ => none).get!

  let coords1 := calculateCoord origin adj1 adj2 graph 1 N
  let coords2 := calculateCoord origin adj1 adj2 graph 2 N

  let true1 := (47, 30)
  let true2 := (29, 59)

  let Δtrue := ((true1.1 : Int) - true2.1, (true1.2 : Int) - true2.2)
  let Δ1_2 := ((coords1.1 : Int) - coords2.1, (coords1.2 : Int) - coords2.2)

  let fixAxes := fixAxis Δtrue Δ1_2
  let fixedAxisΔ := fixAxes Δ1_2
  let fixMag := fixMagnitude Δtrue fixedAxisΔ

  let fix := λ (x, y) => fixMag (fixAxes (x, y))
  let fixed2 := fix coords2
  let shift := ((true2.1 : Int) - fixed2.1, (true2.2 : Int) - fixed2.2)

  let toReal := λ light =>
    let light' := fix light
    (light'.1 + shift.1, light'.2 + shift.2)

  let coords2026 := calculateCoord origin adj1 adj2 graph 2026 N
  toString (toReal coords2026)

end Day06

#eval Day06.part1 (Day06.parse input_sample)
#eval Day06.part1 (Day06.parse input_sample2)
#eval Day06.part1 (Day06.parse input)

#guard Day06.part1 (Day06.parse input_sample) == 6
#guard Day06.part1 (Day06.parse input_sample2) == 13
#guard Day06.part1 (Day06.parse input) == 1360

#eval Day06.part2 (Day06.parse input)
#guard Day06.part2 (Day06.parse input) == "(46, 37)"
