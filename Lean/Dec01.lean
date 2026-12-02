import Std.Data.HashMap

def parse (raw : String) : List Nat :=
  raw.trimAsciiEnd.toString.splitToList (· = '\n') |> .map String.toNat!

def instances : List Nat -> Std.HashMap Nat Nat :=
  List.foldl (λm n ↦
    m.alter n (λo ↦ .some $ if let .some i := o then i + 1 else 1)) ∅

def top3 : Std.HashMap Nat Nat -> Array Nat :=
  .extract (stop := 3) ∘ ((·.1) <$> ·.toArray.mergeSort (·.2 > ·.2))

def bot3 : Std.HashMap Nat Nat -> Array Nat :=
  .extract (stop := 3) ∘ ((·.1) <$> ·.toArray.mergeSort (·.2 ≤ ·.2))

def solve1 := (· |> instances |> top3 |>.prod)

def solve2 := (· |> instances |> bot3 |>.prod)

def test :=
"57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"

example : (test |> parse |> solve1) = 186276 := by native_decide

def main : IO Unit := do
  let handle ← IO.FS.Handle.mk "Puzzle/Dec01.txt" IO.FS.Mode.read
  let raw ← handle.readToEnd
  let input := parse raw
  println! solve1 input
  println! solve2 input
