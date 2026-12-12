import Std

/-! Preservation for a bounds-check elimination fragment.
    A guard records a difference of signed values. Only the guard analysis
    uses mathematical integers. Source additions always wrap at n bits. -/

namespace OCamlCC.Bounds

variable {n : Nat}

inductive Width where
  | one | two | four | eight
  deriving DecidableEq

def Width.size : Width → Int
  | .one => 1
  | .two => 2
  | .four => 4
  | .eight => 8

structure State (n : Nat) where
  regs : Nat → BitVec n
  length : BitVec n
  read : Width → Int → BitVec n

def State.bind (s : State n) (id : Nat) (v : BitVec n) : State n :=
  {s with regs := fun k => if k = id then v else s.regs k}

inductive Atom (n : Nat) where
  | zero
  | lit (v : BitVec n)
  | reg (id : Nat)
  | length
  | add (a b : Atom n)
  deriving DecidableEq

def Atom.eval (s : State n) : Atom n → BitVec n
  | .zero => 0#n
  | .lit v => v
  | .reg id => s.regs id
  | .length => s.length
  | .add a b => a.eval s + b.eval s

structure Fact (n : Nat) where
  src : Atom n
  dst : Atom n
  weight : Int
  deriving DecidableEq

abbrev Fact.holds (s : State n) (f : Fact n) :=
  (f.dst.eval s).toInt - (f.src.eval s).toInt ≤ f.weight

def Fact.negate (f : Fact n) : Fact n := ⟨f.dst, f.src, -f.weight - 1⟩

def Valid (s : State n) (facts : List (Fact n)) :=
  ∀ f ∈ facts, f.holds s

theorem Valid.cons {s : State n} {facts : List (Fact n)} {f : Fact n}
    (ok : Valid s facts) (h : f.holds s) : Valid s (f :: facts) := by
  intro e he
  rcases List.mem_cons.mp he with rfl | tail
  · exact h
  · exact ok e tail

structure Step (n : Nat) where
  dst : Atom n
  weight : Int

structure Certificate (n : Nat) where
  lower : List (Step n)
  upper : List (Step n)

/-- The source of a step is the previous destination. Express accumulation
    as a remaining budget instead of the checked int64 sum in lib/bounds.ml. -/
def replay (facts : List (Fact n)) (src dst : Atom n) (limit : Int) :
    List (Step n) → Bool
  | [] => decide (src = dst ∧ 0 ≤ limit)
  | e :: tail =>
      decide (Fact.mk src e.dst e.weight ∈ facts) &&
      replay facts e.dst dst (limit - e.weight) tail

theorem replay_sound {s : State n} {facts : List (Fact n)}
    (ok : Valid s facts) (src dst : Atom n) (limit : Int) (path : List (Step n))
    (accepted : replay facts src dst limit path = true) :
    (dst.eval s).toInt - (src.eval s).toInt ≤ limit := by
  induction path generalizing src limit with
  | nil =>
      simp [replay] at accepted
      rw [accepted.1]
      omega
  | cons e tail ih =>
      simp only [replay, Bool.and_eq_true, decide_eq_true_eq] at accepted
      have edge := ok _ accepted.1
      change (e.dst.eval s).toInt - (src.eval s).toInt ≤ e.weight at edge
      have rest := ih e.dst (limit - e.weight) accepted.2
      omega

def accepts (facts : List (Fact n)) (i : Atom n) (w : Width) (cert : Certificate n) :=
  replay facts i .zero 0 cert.lower &&
  replay facts .length i (-w.size) cert.upper

abbrev Safe (s : State n) (i : Atom n) (w : Width) :=
  0 ≤ (i.eval s).toInt ∧ (i.eval s).toInt + w.size ≤ s.length.toInt

theorem accepted_safe {s : State n} {facts : List (Fact n)} (ok : Valid s facts)
    (i : Atom n) (w : Width) (cert : Certificate n)
    (accepted : accepts facts i w cert = true) : Safe s i w := by
  simp only [accepts, Bool.and_eq_true] at accepted
  have lo := replay_sound ok _ _ _ _ accepted.1
  have hi := replay_sound ok _ _ _ _ accepted.2
  simp only [Atom.eval, BitVec.toInt_zero] at lo hi
  unfold Safe
  omega

inductive Fault where
  | bounds | divisionByZero
  deriving DecidableEq

inductive Expr (n : Nat) where
  | pure (a : Atom n)
  | bind (id : Nat) (value body : Expr n)
  | branch (guard : Fact n) (yes no : Expr n)
  | div (dividend divisor : Atom n)
  | load (checked : Bool) (index : Atom n) (width : Width)
  deriving DecidableEq

def eval (s : State n) : Expr n → Except Fault (BitVec n)
  | .pure a => .ok (a.eval s)
  | .bind id value body =>
      match eval s value with
      | .error e => .error e
      | .ok v => eval (s.bind id v) body
  | .branch guard yes no => if guard.holds s then eval s yes else eval s no
  | .div a b =>
      if b.eval s = 0 then .error .divisionByZero else .ok ((a.eval s).sdiv (b.eval s))
  | .load checked i w =>
      if checked = true ∧ ¬ Safe s i w then .error .bounds
      else .ok (s.read w (i.eval s).toInt)

/-- Search is arbitrary. No hypothesis about the certificate producer enters
    the preservation theorem. Rebinding a register forgets all prior facts. -/
abbrev Search (n : Nat) := List (Fact n) → Atom n → Width → Certificate n

def optimize (find : Search n) (facts : List (Fact n)) : Expr n → Expr n
  | .bind id value body => .bind id (optimize find facts value) (optimize find [] body)
  | .branch guard yes no =>
      .branch guard (optimize find (guard :: facts) yes)
                    (optimize find (guard.negate :: facts) no)
  | .load checked i w =>
      if accepts facts i w (find facts i w) then .load false i w else .load checked i w
  | e => e

theorem preserve (find : Search n) (p : Expr n) (s : State n)
    (facts : List (Fact n)) (ok : Valid s facts) :
    eval s (optimize find facts p) = eval s p := by
  induction p generalizing s facts with
  | pure _ | div _ _ => rfl
  | bind id value body ihv ihb =>
      simp only [optimize, eval, ihv s facts ok]
      cases eval s value with
      | error => rfl
      | ok v => exact ihb (s.bind id v) [] (by simp [Valid])
  | branch g yes no ihy ihn =>
      simp only [optimize, eval]
      split
      · rename_i h
        exact ihy s _ (ok.cons h)
      · rename_i h
        have neg : g.negate.holds s := by
          simp only [Fact.holds, Fact.negate] at h ⊢
          omega
        exact ihn s _ (ok.cons neg)
  | load checked i w =>
      simp only [optimize]
      split
      · rename_i accepted
        have safe := accepted_safe ok i w _ accepted
        simp [eval, safe]
      · rfl

theorem compile_correct (find : Search n) (p : Expr n) (s : State n) :
    eval s (optimize find [] p) = eval s p :=
  preserve find p s [] (by simp [Valid])

/- The exact_expression regression guards the same wrapping i+1 on both
   sides, so no unsafe cancellation of the offset is needed. -/
def next (n : Nat) : Atom n := .add (.reg 0) (.lit 1)

def guarded (n : Nat) (checked : Bool) (w : Width) : Expr n :=
  .branch ⟨next n, .zero, 0⟩
    (.branch ⟨.length, next n, -1⟩ (.load checked (next n) w) (.pure .zero))
    (.pure .zero)

def direct : Search n := fun _ i _ =>
  ⟨[⟨.zero, 0⟩], [⟨i, -1⟩]⟩

example : optimize direct [] (guarded 31 true .one) = guarded 31 false .one := by decide
example : optimize direct [] (guarded 63 true .one) = guarded 63 false .one := by decide
-- The incomplete_word regression requires all four bytes to be in bounds.
example : optimize direct [] (guarded 63 true .four) = guarded 63 true .four := by decide

-- In can_wrap_low the lower guard concerns i, not the wrapped i+1.
def wrapping (checked : Bool) : Expr 31 :=
  .branch ⟨.reg 0, .zero, 0⟩
    (.branch ⟨.length, next 31, -1⟩ (.load checked (next 31) .one) (.pure .zero))
    (.pure .zero)

def maximal : State 31 :=
  {regs := fun _ => 1073741823, length := 1, read := fun _ _ => 0}

example : optimize direct [] (wrapping true) = wrapping true := by decide
example : eval maximal (wrapping true) = .error .bounds := by rfl
example : eval maximal (wrapping false) = .ok 0 := by rfl

end OCamlCC.Bounds
