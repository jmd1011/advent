import Advent.Day01

open Std

namespace Day01

/-- Step 1: Prove counting is correct. --/
theorem countInto_count (xs : List Nat) (m : ContainerMap) (x : Nat) :
  (countInto m xs).getD x 0 = m.getD x 0 + xs.count x :=
  by induction xs generalizing m with
  | nil => simp [countInto]
  | cons a rest ih =>
    simp only [countInto, List.foldl_cons] at ih ⊢
    simp only [ih, HashMap.getD_insert, List.count_cons]
    split <;> simp_all <;> omega

theorem countMap_count (xs : List Nat) (x : Nat) :
  (countMap xs).getD x 0 = xs.count x :=
  by induction xs with simp [countMap, countInto_count]

/-- Step 2: Prove keys are correct. --/
theorem countInto_keys (xs : List Nat) (m : ContainerMap) (x : Nat) :
  (countInto m xs).contains x = (m.contains x || xs.contains x) :=
  by induction xs generalizing m with
  | nil => simp [countInto]
  | cons a rest ih =>
    simp only [countInto, List.foldl_cons] at ih ⊢
    simp only [ih, HashMap.contains_insert, List.contains_cons]
    grind

theorem countMap_keys (xs : List Nat) (x : Nat) :
  (countMap xs).contains x = xs.contains x :=
  by simp [countMap, countInto_keys]

/-- Step 3: Prove the built list has the right pairs. --/
theorem buildList_pairs {f : Comp} (xs : List Nat) (k v : Nat) :
  (k, v) ∈ (buildList xs : CompList f).toList ↔ k ∈ xs ∧ v = xs.count k :=
  by
  simp only [buildList, CompareList.toList]
  simp only [List.mem_mergeSort]
  simp only [HashMap.mem_toList_iff_getElem?_eq_some]
  constructor
  · intro h
    constructor
    · have hk : (countMap xs).contains k = true := by
        simp [HashMap.contains_eq_isSome_getElem?, h]
      rw [countMap_keys] at hk
      simpa using hk
    · have hc := countMap_count xs k
      rw [HashMap.getD_eq_getD_getElem?, h] at hc
      simpa using hc
  · intro h
    obtain ⟨hk, hv⟩ := h
    subst hv
    have hc := countMap_count xs k
    have hm : (countMap xs).contains k = true := by
      rw [countMap_keys]
      simpa using hk
    rw [HashMap.getD_eq_getD_getElem?] at hc
    rw [HashMap.contains_eq_isSome_getElem?] at hm
    cases hl : (countMap xs)[k]? with
    | none =>
      rw [hl] at hm
      contradiction
    | some w =>
      rw [hl] at hm
      grind

theorem buildList_keys_nodup {f : Comp} (xs : List Nat) :
  ((buildList xs : CompList f).toList.map (·.1)).Nodup :=
  by
  simp only [buildList, CompareList.toList]
  have hperm := (List.mergeSort_perm (countMap xs).toList f).map (·.1)
  rw [hperm.nodup_iff]
  have hkeys := (countMap xs).distinct_keys
  grind

theorem top_nodup { f : Comp } (xs : List Nat) :
  (((buildList xs : CompList f).toList.take 3).map (·.1)).Nodup :=
  by
  simp only [buildList, CompareList.toList]
  have hperm := (List.mergeSort_perm (countMap xs).toList f).map (·.1)
  apply List.Nodup.sublist ((List.take_sublist 3 _).map _)
  have hkeys := (countMap xs).distinct_keys
  grind

theorem top_length { f : Comp } (xs : List Nat) (a b c : Nat) (ha : a ∈ xs) (hb : b ∈ xs) (hc : c ∈ xs)
  (hab : a ≠ b) (hac : a ≠ c) (hbc : b ≠ c) :
  ((buildList xs : CompList f).toList.take 3).length = 3 :=
  by
  have h1 := (@buildList_pairs f xs a (xs.count a)).mpr ⟨ha, rfl⟩
  have h2 := (@buildList_pairs f xs b (xs.count b)).mpr ⟨hb, rfl⟩
  have h3 := (@buildList_pairs f xs c (xs.count c)).mpr ⟨hc, rfl⟩
  simp_all only [buildList, CompareList.toList, List.mem_mergeSort]
  rw [List.length_take, List.length_mergeSort]
  generalize (countMap xs).toList = l at h1 h2 h3 ⊢
  match l, h1, h2, h3 with
  | [], _, _, _ => grind
  | [_], _, _, _ => grind
  | [_, _] , _, _, _ => grind
  | _ :: _ :: _ :: _, _, _, _ => grind

/-- Step 4: The built list is sorted by `f`. --/
theorem buildList_sorted {f : Comp}
  (trans : ∀ a b c, f a b = true → f b c = true → f a c = true)
  (total : ∀ a b, (f a b || f b a) = true) (xs : List Nat) :
  (buildList xs : CompList f).toList.Pairwise (fun a b => f a b = true) :=
  by
  simp only [CompareList.toList, buildList]
  exact List.pairwise_mergeSort trans total _

theorem ge_trans : ∀ a b c : Nat × Nat,
  a.2 ≥ b.2 → b.2 ≥ c.2 → a.2 ≥ c.2 := by grind

theorem ge_total : ∀ a b : Nat × Nat, a.2 ≥ b.2 ∨ b.2 ≥ a.2 := by grind

theorem buildList_sorted_max (xs : List Nat) :
  (buildList xs : MaxList).toList.Pairwise (fun a b => a.2 ≥ b.2) :=
  by
  have h := buildList_sorted (f := fun a b => decide (a.2 ≥ b.2))
    (by simpa using ge_trans) (by simpa using ge_total) xs
  simpa using h

theorem le_trans : ∀ a b c : Nat × Nat,
  a.2 ≤ b.2 → b.2 ≤ c.2 → a.2 ≤ c.2 := by grind

theorem le_total : ∀ a b : Nat × Nat, a.2 ≤ b.2 ∨ b.2 ≤ a.2 := by grind

theorem buildList_sorted_min (xs : List Nat) :
  (buildList xs : MinList).toList.Pairwise (fun a b => a.2 ≤ b.2) :=
  by
  have h := buildList_sorted (f := fun a b => decide (a.2 ≤ b.2))
    (by simpa using le_trans) (by simpa using le_total) xs
  simpa using h

/-- Step 5: No tie at the cutoff; first 3 els are larger than all others. --/
theorem top3_gt_rest (l : List (Nat × Nat))
  (sorted : l.Pairwise (λ a b => a.2 ≥ b.2)) (noTie : NoTie34 l) :
  ∀ a ∈ l.take 3, ∀ b ∈ l.drop 3, a.2 > b.2 := by
  match l, sorted, noTie with
    | [], _, _ | [_], _, _ | [_, _], _, _ | [_, _, _], _, _ => simp
    | a :: b :: c :: d :: rest, sorted, noTie =>
      simp only [List.take_succ_cons, List.take_zero, List.mem_cons, List.not_mem_nil, or_false,
        List.drop_succ_cons, List.drop_zero, gt_iff_lt, forall_eq_or_imp, Prod.forall, forall_eq]
      simp only [NoTie34] at noTie
      simp [List.pairwise_cons] at sorted
      grind

theorem top3_lt_rest (l : List (Nat × Nat))
  (sorted : l.Pairwise (λ a b => a.2 ≤ b.2)) (noTie : NoTie34 l) :
  ∀ a ∈ l.take 3, ∀ b ∈ l.drop 3, a.2 < b.2 := by
  match l, sorted, noTie with
    | [], _, _ | [_], _, _ | [_, _], _, _ | [_, _, _], _, _ => simp
    | a :: b :: c :: d :: rest, sorted, noTie =>
      simp only [List.take_succ_cons, List.take_zero, List.mem_cons, List.not_mem_nil, or_false,
        List.drop_succ_cons, List.drop_zero, forall_eq_or_imp, Prod.forall, forall_eq]
      simp only [NoTie34] at noTie
      simp [List.pairwise_cons] at sorted
      grind

/-- Step 6: Prove that part1 and part2 are right. --/
theorem part1_correct (xs : List Nat) (noTie : NoTie34 (buildList xs : MaxList).toList) :
  let top := (buildList xs : MaxList).toList.take 3
  part1 (buildList xs) = (top.map (·.1)).foldl (· * ·) 1
  ∧ (∀ p ∈ top, p.1 ∈ xs ∧ p.2 = xs.count p.1)
  ∧ (∀ p ∈ top, ∀ k ∈ xs, k ∉ top.map (·.1) → xs.count k < p.2) :=
  by
  intro top
  refine ⟨?_, ?_, ?_⟩
  · intros
    simp only [part1, solve]
    change List.foldl (fun x1 x2 => x1 * x2.fst) 1 top = _
    rw [List.foldl_map]
  · intro p hp
    have hmem := List.mem_of_mem_take hp
    have h3 := buildList_pairs (f := fun a b => decide (a.2 ≥ b.2)) xs p.1 p.2
    have himp := h3.mp
    have hres := himp hmem
    exact hres
  · intro p hp k hk hnot
    have hkmem := (buildList_pairs (f := fun a b => decide (a.2 ≥ b.2)) xs k (xs.count k)).mpr ⟨hk, rfl⟩
    rw [← List.take_append_drop 3 (buildList xs : MaxList).toList, List.mem_append] at hkmem
    cases hkmem with
    | inl in_top_h =>
      grind
    | inr in_bot_h =>
      have h5 := top3_gt_rest _ (buildList_sorted_max xs) noTie p hp (k, xs.count k) in_bot_h
      exact h5

theorem part2_correct (xs : List Nat) (noTie : NoTie34 (buildList xs : MinList).toList) :
  let top := (buildList xs : MinList).toList.take 3
  part2 (buildList xs) = (top.map (·.1)).foldl (· * ·) 1
  ∧ (∀ p ∈ top, p.1 ∈ xs ∧ p.2 = xs.count p.1)
  ∧ (∀ p ∈ top, ∀ k ∈ xs, k ∉ top.map (·.1) → xs.count k > p.2) :=
  by
  intro top
  refine ⟨?_, ?_, ?_⟩
  · intros
    simp only [part2, solve]
    change List.foldl (fun x1 x2 => x1 * x2.fst) 1 top = _
    rw [List.foldl_map]
  · intro p hp
    have hmem := List.mem_of_mem_take hp
    have h3 := buildList_pairs (f := fun a b => decide (a.2 ≤ b.2)) xs p.1 p.2
    have himp := h3.mp
    have hres := himp hmem
    exact hres
  · intro p hp k hk hnot
    have hkmem := (buildList_pairs (f := fun a b => decide (a.2 ≤ b.2)) xs k (xs.count k)).mpr ⟨hk, rfl⟩
    rw [← List.take_append_drop 3 (buildList xs : MinList).toList, List.mem_append] at hkmem
    cases hkmem with
    | inl in_top_h =>
      grind
    | inr in_bot_h =>
      have h5 := top3_lt_rest _ (buildList_sorted_min xs) noTie p hp (k, xs.count k) in_bot_h
      exact h5

end Day01
