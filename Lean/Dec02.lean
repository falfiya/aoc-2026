import Aesop

namespace Part1

inductive Color where
| Red
| Orange
| Yellow
| Green
| Blue
| Indigo
| Violet
deriving Inhabited, BEq

def Color.next : Color -> Color
| .Red => .Orange
| .Orange => .Yellow
| .Yellow => .Green
| .Green => .Blue
| .Blue => .Indigo
| .Indigo => .Violet
| .Violet => .Red

instance : ToString Color where
  toString
  | .Red => "r"
  | .Orange => "o"
  | .Yellow => "y"
  | .Green => "g"
  | .Blue => "b"
  | .Indigo => "i"
  | .Violet => "v"

def Colors := List Color
instance : ToString Colors where
  toString
  | [] => "∅"
  | self => self.map toString |> .join

def parse (s : String) : Colors := s.toList.map λx ↦
  match x with
  | 'r' => .Red
  | 'o' => .Orange
  | 'y' => .Yellow
  | 'g' => .Green
  | 'b' => .Blue
  | 'i' => .Indigo
  | 'v' => .Violet
  | x => panic! s!"Unexpected character {x}"

structure State where
  current : Color
  program : Colors
  visited : Colors
def State.fromProgram P := State.mk .Red P []

instance : ToString State where
  toString self := s!"{self.visited}[{self.current}] \{{self.program}}"

inductive Small (s : State) : State -> Prop where
| Match : s.program = x::xs -> x = current ->
  Small s ⟨s.current.next, xs, current::s.visited⟩
| NoMatch : s.program = x::xs -> x ≠ current ->
  Small s ⟨s.current.next, x::xs, current::s.visited⟩

inductive Big : State -> State -> Prop where
| Cis s s' : s'.program = [] -> Small s s' -> Big s s'
| Trans s₁ s₂ s₃ : Small s₁ s₂ -> Big s₂ s₃ -> Big s₁ s₃

def eval (program : Colors) (visited := 0) : Nat :=
  match s.program with
  | [] => count
  | 

def startWith := State.fromProgram ∘ parse

example : Big (startWith "roygbv") s' -> s'.visited.length = 11 := by
  sorry

end Part1


