"""Exercise the real typed workspace and solver against the design examples."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-prove-") as tmp:
    root = Path(tmp)

    def cli(*args, fails=False):
        result = subprocess.run([tool, *args], cwd=root, text=True, capture_output=True,
                                env=dict(os.environ, OCPKG_CACHE=str(root / "cache")),
                                timeout=180)
        assert (result.returncode != 0) == fails, (args, result.stdout, result.stderr)
        return result.stdout

    def prove(*args, fails=False):
        return json.loads(cli("prove", "--json", *args, fails=fails))["obligations"]

    cli("init", "proofs")
    impl = root / "src" / "math.ml"
    spec = root / "src" / "math.mli"
    spec.write_text("""val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2 *)
""")
    impl.write_text("let midpoint x y = (x + y) / 2\n")
    bad = prove("Math.midpoint", fails=True)
    witness = next(o for o in bad if o["status"] == "counterexample")
    assert witness["location"]["start"]["line"] == 4 and witness["int_bits"] == 63, witness
    assert int(witness["inputs"]["low"]) + int(witness["inputs"]["high"]) >= 2**62, witness
    impl.write_text("let midpoint x y = x + (y - x) / 2\n")
    good = prove("--export", "proofs")
    assert len([o for o in good if o["kind"] == "ensures"]) == 2, good
    assert all(o["status"] == "proved" for o in good), good
    assert list((root / "proofs").glob("*.smt2"))
    warm = prove("Math.midpoint")
    assert any(o["kind"] == "requires" for o in warm), warm
    assert all(o["cached"] for o in warm), warm
    spec.write_text("""val edge : int array -> int -> int
(*@ r = edge a i ensures i < 0 -> r = 0 *)
""")
    edge = """let edge (a : int array) i =
  if i >= 0 && i <= 1073741823 && i + 1 < Array.length a
  then a.(i + 1) else 0
"""
    impl.write_text(edge)
    native = prove()
    assert any(o["kind"] == "bounds" and o["status"] == "proved" for o in native), native
    embedded = prove("--target", "embedded", fails=True)
    bad = next(o for o in embedded if o["status"] == "counterexample")
    assert bad["kind"] == "bounds" and bad["inputs"]["i"] == "1073741823", bad
    assert bad["location"]["start"]["line"] == 3, bad
    impl.write_text(edge.replace("i + 1 < Array.length a", "i < Array.length a - 1"))
    prove("--target", "embedded")
    assert all(o["cached"] for o in prove("--target", "embedded"))
    impl.write_text(impl.read_text() + "let unrelated = 4\n")
    assert all(o["cached"] for o in prove("--target", "embedded"))
    spec.write_text("""val resolve : int option -> int
(*@ r = resolve x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = 0 *)
""")
    impl.write_text("let resolve x = match x with Some n -> n | None -> 0\n")
    prove()
    impl.write_text("let resolve x = match x with Some n -> n | None -> 1\n")
    assert any(o["inputs"].get("x.is_some") == "false" for o in prove(fails=True))
    spec.write_text("""val count : int -> int
(*@ r = count n requires n >= 0 ensures r = n *)
""")
    count = """let count n =
  assert (n >= 0);
  let rec loop i sum =
    assert (i >= 0 && i <= n && sum = i);
    if i < n then loop (i + 1) (sum + 1) else sum
  in loop 0 0
"""
    impl.write_text(count)
    proved = prove("--target", "embedded")
    assert {"lemma", "invariant initial", "invariant step", "progress", "ensures"} <= {
        o["kind"] for o in proved}, proved
    for before, after, failure in [
            ("sum + 1", "sum + 2", "invariant step"),
            ("loop 0 0", "loop 0 1", "invariant initial"),
            ("loop (i + 1) (sum + 1)", "loop i sum", "progress"),
            ("assert (n >= 0)", "assert (n > 0)", "lemma")]:
        impl.write_text(count.replace(before, after))
        findings = prove(fails=True)
        assert any(o["kind"] == failure and o["status"] == "counterexample"
                   for o in findings), findings
    # A loop step can write an array. Facts from before the loop end there
    # unless the invariant carries them.
    spec.write_text("""val last : int array -> int
(*@ r = last a
    requires Array.length a = 1 && Array.get a 0 = 0
    ensures r = 0 *)
""")
    stores = """let last (a : int array) =
  let rec loop i =
    assert (i >= 0 && i <= 1);
    if i < 1 then loop (a.(0) <- 5; i + 1) else a.(0)
  in loop 0
"""
    impl.write_text(stores)
    findings = prove(fails=True)
    assert any(o["kind"] == "ensures" and o["status"] == "counterexample"
               for o in findings), findings
    # The invariant reads the array left by the previous step.
    impl.write_text(stores.replace("i <= 1)", "i <= 1 && a.(0) = 0)"))
    findings = prove(fails=True)
    assert any(o["kind"] == "invariant step" and o["status"] == "counterexample"
               for o in findings), findings
    impl.write_text(stores.replace("i <= 1)", "i <= 1 && a.(0) = 0)").replace("<- 5", "<- 0"))
    prove()
    # A possible alias of the written array changes with it.
    spec.write_text("""val other : int array -> int array -> int
(*@ r = other a b
    requires Array.length a = 1 && Array.length b = 1 && Array.get b 0 = 0
    ensures r = 0 *)
""")
    other = stores.replace("last (a : int array)", "other (a : int array) (b : int array)") \
        .replace("else a.(0)", "else b.(0)")
    impl.write_text(other)
    findings = prove(fails=True)
    assert any(o["kind"] == "ensures" and o["status"] == "counterexample"
               for o in findings), findings
    # A write clause and a disjoint precondition frame the other array.
    spec.write_text("""val other : int array -> int array -> int
(*@ r = other a b
    writes {a}
    requires Array.length a = 1 && Array.length b = 1 && Array.get b 0 = 0
    requires Array.disjoint a b
    ensures r = 0 *)
""")
    prove()
    # A loop that only reads keeps every earlier fact.
    spec.write_text("""val scan : int array -> int
(*@ r = scan a
    requires Array.length a = 1 && Array.get a 0 = 7
    ensures r = 7 *)
""")
    impl.write_text(stores.replace("last", "scan").replace("a.(0) <- 5; i + 1", "i + 1"))
    prove()
    spec.write_text("val f : int -> int\n(*@ r = f x ensures r = 0 *)\n")
    impl.write_text("let f x = 0 / x\n")
    division = prove(fails=True)
    assert [(o["kind"], o["status"]) for o in division] == [
        ("division", "counterexample"), ("ensures", "blocked")], division
    spec.write_text("val f : int -> int\n(*@ r = f x requires x <> x ensures r <> r *)\n")
    impossible = prove(fails=True)
    assert [o["status"] for o in impossible] == ["inconsistent", "blocked", "blocked"], impossible
    assert not any(o["cached"] for o in prove(fails=True))
    spec.write_text("val f : int -> int\n(*@ r = f x ensures r = x + 1 *)\n")
    impl.write_text("let f x = x + 1\n")
    overflow = prove("--target", "embedded", fails=True)
    assert overflow[0]["kind"] == "contract overflow" and overflow[0]["inputs"]["x"] == "1073741823"
    spec.write_text("""val f : int array -> int
(*@ r = f a requires Array.length a > 0 ensures r = 0 *)
""")
    impl.write_text("let f (a : int array) = a.(0)\n")
    model = prove(fails=True)[-1]["inputs"]
    assert int(model["a.length"]) > 0 and int(model["a.read0.value"]) != 0, model
    spec.write_text("val f : int -> int option\n(*@ r = f x ensures Option.is_some r -> Option.get r = x *)\n")
    impl.write_text("let f (_ : int) : int option = None\n")
    prove()
    spec.write_text("val f : int -> int\n(*@ r = f x ensures r = x *)\n")
    impl.write_text("let ( + ) x y = x - y\nlet f x = x + 1\n")
    assert prove(fails=True)[0]["status"] == "unsupported"
    cli("prove", "Missing.f", fails=True)
    spec.write_text("""val id : int -> int
(*@ r = id x ensures r = x *)
val default : int -> int option -> int
(*@ r = default fallback x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = fallback *)
""")
    impl.write_text("""let id x = x
let default fallback = function Some x -> x | None -> fallback
""")
    assert {o["symbol"] for o in prove()} == {"Math.id", "Math.default"}
    # A syntactically familiar type name can hide a different public type.
    spec.write_text("type int = A | B\nval id : int -> int\n(*@ r = id x ensures r = x *)\n")
    impl.write_text("type int = A | B\nlet id x = x\n")
    assert prove(fails=True)[0]["status"] == "unsupported"

    # Capability checks work independently alongside value predicates.
    (root / "src" / "config.ml").write_text('let present () = Sys.file_exists "cfg"\n')
    (root / "src" / "parser.mli").write_text(
        "val accepts : int -> bool\n(*@ r = accepts n\n    needs {}\n    ensures r = (n >= 0) *)\n"
    )
    (root / "src" / "parser.ml").write_text("let accepts n = let _ = Config.present () in n >= 0\n")
    cap_obs = prove("Parser.accepts", fails=True)
    by_kind = {o["kind"]: o for o in cap_obs}
    assert by_kind["needs"]["status"] == "conflict", cap_obs
    assert by_kind["needs"]["via"] == ["Config.present -> Sys.file_exists"], cap_obs
    assert by_kind["implementation"]["status"] == "unsupported", cap_obs
    (root / "src" / "parser.ml").write_text("let accepts n = n >= 0\n")
    repaired = prove("Parser.accepts")
    assert {o["kind"] for o in repaired} == {"needs", "ensures"}, repaired
    assert all(o["status"] == "proved" for o in repaired), repaired
