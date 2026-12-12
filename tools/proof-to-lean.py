#!/usr/bin/env python3
"""Turn an ocpkg SMT counterexample search into an editable Lean 4 theorem."""
import argparse
import hashlib
from pathlib import Path
import re


def commands(source):
    stack = [[]]
    for token in re.findall(r"[()]|[^()\s]+", re.sub(r";[^\n]*", "", source)):
        if token == "(":
            stack.append([])
        elif token == ")":
            if len(stack) == 1:
                raise ValueError("unexpected ')'")
            body = stack.pop()
            stack[-1].append(body)
        else:
            stack[-1].append(token)
    if len(stack) != 1:
        raise ValueError("unclosed '('")
    return stack[0]


def sort(ty):
    match ty:
        case "Bool":
            return "Bool"
        case ["_", "BitVec", str(n)] if re.fullmatch("[1-9][0-9]*", n):
            return f"BitVec {n}"
        case ["Array", index, element]:
            return f"({sort(index)} → {sort(element)})"
        case _:
            raise ValueError(f"unsupported sort {ty}")


def term(expr):
    match expr:
        case str(x) if re.fullmatch(r"v[0-9]+|true|false", x):
            return x
        case ["_", str(bv), str(n)] if re.fullmatch("bv[0-9]+", bv):
            ty = sort(["_", "BitVec", n])
            return f"({bv[2:]} : {ty})"
        case ["not", x]:
            return f"(!{term(x)})"
        case ["bvneg", x]:
            return f"(-{term(x)})"
        case ["select", xs, i]:
            return f"({term(xs)} {term(i)})"
        case ["ite", cond, x, y]:
            return f"(if {term(cond)} then {term(x)} else {term(y)})"
        case [["_", "sign_extend", str(extra)], x] if re.fullmatch("[0-9]+", extra):
            return f"(sext {extra} {term(x)})"
        case ["=>", x, y]:
            return f"(!{term(x)} || {term(y)})"
        case [str(op), x, y]:
            infix = {"=": "==", "distinct": "!=", "and": "&&", "or": "||",
                     "bvadd": "+", "bvsub": "-", "bvmul": "*"}
            if op in infix:
                return f"({term(x)} {infix[op]} {term(y)})"
            if op in ("bvsgt", "bvsge"):
                x, y = y, x
            # smtSDiv, unlike BitVec.sdiv, matches bvsdiv even at zero.
            signed = {"bvslt": "slt", "bvsgt": "slt", "bvsle": "sle", "bvsge": "sle",
                      "bvsdiv": "smtSDiv", "bvsrem": "srem"}
            if op in signed:
                return f"(BitVec.{signed[op]} {term(x)} {term(y)})"
    raise ValueError(f"unsupported term {expr}")


def translate(data):
    source = data.decode("utf-8")
    if re.search(r"^; (?:feasibility|OCamlCC .*?-requires)$", source, re.MULTILINE):
        raise ValueError("precondition feasibility needs a witness")
    script = commands(source)
    if (len(script) < 3 or script[0] not in (["set-logic", "QF_BV"], ["set-logic", "QF_AUFBV"])
            or script[-1] != ["check-sat"]):
        raise ValueError("expected one ocpkg SMT query")
    params, definitions, assertions = [], [], []
    bound = set()
    for command in script[1:-1]:
        match command:
            case ["assert", goal]:
                assertions.append(term(goal))
                continue
            case ["declare-const", str(name), ty]:
                params.append(f"({name} : {sort(ty)})")
            case ["define-fun", str(name), [], ty, body]:
                definitions.append(f"    let {name} : {sort(ty)} := {term(body)}")
            case _:
                raise ValueError(f"unsupported command {command}")
        if not re.fullmatch("v[0-9]+", name) or name in bound:
            raise ValueError(f"invalid or duplicate variable {name}")
        bound.add(name)
    if not assertions:
        raise ValueError("missing assertion")
    digest = hashlib.sha256(data).hexdigest()
    return "\n".join([
        "import Std.Tactic.BVDecide", "",
        "private abbrev sext {w : Nat} (n : Nat) (x : BitVec w) : BitVec (w+n) :=",
        "  x.signExtend (w+n)", "",
        f"-- Source SMT-LIB SHA-256 {digest}",
        "set_option autoImplicit false in",
        "-- Preserve all declarations, including intermediate values unused by this goal.",
        "set_option linter.unusedVariables false in",
        f"theorem replay_{digest[:16]} {' '.join(params)} :",
        *definitions,
        f"    ({' && '.join(assertions)}) = false := by",
        "  try simp only [sext, Nat.reduceAdd]", "  all_goals bv_decide", "",
    ])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("obligation", type=Path)
    args = parser.parse_args()
    try:
        print(translate(args.obligation.read_bytes()), end="")
    except (ValueError, OSError) as e:
        parser.error(str(e))
