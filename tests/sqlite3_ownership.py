"""Check the ARC references transferred by the SQLite C entry points.

Explore both outcomes of guards and every switch arm. Scalar calculations
are opaque. Follow local value aliases and stores into fresh scanned blocks.
Only allocation, retain and transfer are supported on these paths.
"""
import argparse
from pathlib import Path
from tempfile import TemporaryDirectory

from c_words import declarations
from ownership_proofs import check


PORT = Path("packages/ports/sqlite3")
GETTERS = ("column_text", "column_blob", "column_name", "column",
           "column_decltype", "bind_parameter_name")
# Argument IDs follow the ABI at the external call. Zero is an immediate.
ENTRIES = {name + "_bc": (-1, 0) for name in GETTERS}
ENTRIES.update(backup_init=(-1, -2, -3, -4), backup_step_bc=(-1, 0),
               backup_finish=(-1,), backup_remaining_bc=(-1,), backup_pagecount_bc=(-1,))

# Trusted summaries for valid input, successful allocation and ordinary
# returns. These calls do not change ownership of OCaml arguments. SQLite
# buffers and database user counts are separate from ARC references.
SCALAR = {
    "number", "string_val", "safe_get_stmtw", "range_check", "check_db",
    "raise_sqlite3_current", "get_backup", "release_db_user",
    "sqlite3_column_count", "sqlite3_column_bytes", "sqlite3_column_type",
    "sqlite3_column_int64", "sqlite3_column_double", "sqlite3_bind_parameter_count",
    *("sqlite3_" + name for name in GETTERS if name != "column"),
    *("sqlite3_" + name.removesuffix("_bc") for name in ENTRIES if name.startswith("backup_")),
}
LEAF = {"caml_copy_string", "caml_alloc_initialized_string",
        "caml_copy_double", "ocamlcc_boxed_int64"}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def unwrap(node):
    while node["kind"] in ("ImplicitCastExpr", "CStyleCastExpr", "ParenExpr", "ConstantExpr"):
        node, = node["inner"]
    return node


def name(node):
    node = unwrap(node)
    require(node["kind"] == "DeclRefExpr", "expected a direct reference")
    return node["referencedDecl"]["name"]


def literal(node):
    node = unwrap(node)
    require(node["kind"] == "IntegerLiteral", "nonconstant layout or field index")
    return int(node["value"])


def switch_arms(body):
    require(body["kind"] == "CompoundStmt", "unexpected switch body")
    arms = {}
    active = None
    for node in body["inner"]:
        kind = node["kind"]
        if kind in ("CaseStmt", "DefaultStmt"):
            require(active is None, "switch fallthrough")
            active = literal(node["inner"][0]) if kind == "CaseStmt" else "default"
            arms[active] = [node["inner"][-1]]
        elif kind == "BreakStmt":
            active = None
        else:
            require(active is not None, "statement outside case")
            arms[active].append(node)
    require(set(arms) == {1, 2, 3, 4, 5, "default"}, "unexpected SQLite column types")
    return list(arms.values())


class Split(Exception):
    """Replay this prefix for each of the alternatives."""


class Trace:
    # None denotes a C scalar or native pointer, 0 a tagged immediate,
    # negative IDs borrowed inputs, and positive IDs distinct fresh blocks.
    def __init__(self, functions, choices):
        self.functions = functions
        self.choices = iter(choices)
        self.owned = []
        self.fields = {}

    def choose(self, count):
        choice = next(self.choices, None)
        if choice is None:
            raise Split(count)
        return choice

    def fresh(self, slots=()):
        obj = len(self.fields) + 1
        self.fields[obj] = dict.fromkeys(slots)
        self.owned.append(obj)
        return obj

    def call(self, fn, args):
        definition = self.functions[fn]
        params = [n["name"] for n in definition["inner"] if n["kind"] == "ParmVarDecl"]
        require(len(params) == len(args), "arity of " + fn)
        result = self.statement(definition["inner"][-1], dict(zip(params, args)))
        require(result is not None, "missing OCaml return in " + fn)
        return result

    def expr(self, node, env):
        node = unwrap(node)
        kind = node["kind"]
        xs = node.get("inner", [])
        if kind == "DeclRefExpr":
            return env[name(node)]
        if kind in ("IntegerLiteral", "StringLiteral"):
            return None
        if kind == "UnaryExprOrTypeTraitExpr" and node["name"] == "sizeof":
            return None
        if kind == "MemberExpr" and node["name"] in ("stmt", "db", "handle", "dst", "src", "ref_count"):
            self.expr(xs[0], env)
            return None
        if (node.get("opcode") in ("!", "&", "-", "==", ">=", "<=", "||")
                or kind == "ConditionalOperator"):
            # Guards can short-circuit. No ownership effects may occur here.
            before = len(self.owned)
            for x in xs:
                self.expr(x, env)
            require(len(self.owned) == before, "ownership effect in scalar expression")
            return None
        require(kind == "CallExpr", "unsupported expression " + kind)
        fn = name(xs[0])
        args = [self.expr(x, env) for x in xs[1:]]
        if fn in SCALAR:
            return None
        if fn == "integer":
            return 0
        if fn in LEAF:
            return self.fresh()
        if fn in ("caml_alloc_n", "caml_alloc_tagged"):
            require(literal(xs[1]) == 1, "expected one scanned field")
            return self.fresh([0])
        if fn == "arc_alloc":
            require((literal(xs[1]), literal(xs[2])) == (251, 2), "unexpected backup layout")
            return self.fresh(["dst", "src"])
        if fn == "arc_retain_val":
            obj, = args
            require(obj is not None, "retain of unknown value")
            if obj:
                self.owned.append(obj)
            return None
        require(fn in self.functions, "unknown call " + fn)
        return self.call(fn, args)

    def statement(self, node, env):
        kind = node["kind"]
        xs = node.get("inner", [])
        if kind == "CompoundStmt":
            for item in xs:
                result = self.statement(item, env)
                if result is not None:
                    return result
        elif kind == "DeclStmt":
            for decl in xs:
                var = decl["name"]
                require(decl["kind"] == "VarDecl" and var not in env, "unexpected local")
                init = decl.get("inner", [])
                require(len(init) <= 1, "unexpected initializer")
                env[var] = self.expr(init[0], env) if init else None
        elif kind == "ReturnStmt":
            obj = self.expr(xs[0], env)
            require(obj is not None, "return of unknown value")
            return obj
        elif kind == "IfStmt":
            cond, yes = xs
            self.expr(cond, env)
            if self.choose(2):
                return self.statement(yes, env)
        elif kind == "SwitchStmt":
            self.expr(xs[0], env)
            arms = switch_arms(xs[1])
            for item in arms[self.choose(len(arms))]:
                require(self.statement(item, env) is None, "early switch return")
        elif kind == "BinaryOperator" and node["opcode"] == "=":
            lhs = unwrap(xs[0])
            obj = self.expr(xs[1], env)
            if lhs["kind"] == "DeclRefExpr":
                var = name(lhs)
                require(var in env, "nonlocal store")
                env[var] = obj
                return
            base = self.expr(lhs["inner"][0], env)
            if lhs["kind"] == "MemberExpr" and lhs["name"] == "handle":
                require(obj is None, "OCaml reference stored in native field")
                return
            require(lhs["kind"] in ("ArraySubscriptExpr", "MemberExpr"), "unknown store")
            slot = lhs["name"] if lhs["kind"] == "MemberExpr" else literal(lhs["inner"][1])
            require(base in self.fields and slot in self.fields[base], "unscanned store")
            require(obj is not None and self.fields[base][slot] is None, "unknown or repeated store")
            self.fields[base][slot] = obj
        elif kind == "AtomicExpr":
            # SQLite callback lifetime bookkeeping, independent of ARC.
            for x in xs:
                self.expr(x, env)
        elif kind == "CallExpr":
            self.expr(node, env)
        else:
            raise ValueError("unsupported statement " + kind)

    def transfers(self, root):
        """Count the caller's root and each reachable owning edge once."""
        seen = set()

        def walk(obj, ancestors):
            require(obj is not None, "uninitialized field")
            if not obj:
                return
            yield obj
            require(obj not in ancestors, "cyclic result")
            if obj in self.fields and obj not in seen:
                seen.add(obj)
                for child in self.fields[obj].values():
                    yield from walk(child, ancestors | {obj})

        return list(walk(root, set()))


def paths(functions, entry, args):
    todo = [()]
    while todo:
        prefix = todo.pop()
        trace = Trace(functions, prefix)
        try:
            result = trace.call(entry, args)
            yield trace.owned, trace.transfers(result)
        except Split as split:
            todo.extend(prefix + (i,) for i in range(split.args[0]))
        except (KeyError, ValueError) as error:
            raise SystemExit(f"{entry} path {prefix}: {error}") from error


def credits(objects):
    # A counterexample selects one arbitrary block. Arguments may alias
    # one another, but each allocation is distinct from every input.
    terms = [f"(credit {obj})" if obj > 0 else f"(credit arg{-obj})" for obj in objects]
    return "(+ 0 " + " ".join(terms) + ")" if terms else "0"


def definitions(source):
    required = {"ocaml_sqlite3_" + op for op in [*ENTRIES, *GETTERS]}
    required.update({"Val_string_option", "Val_rc"})
    selectors = ("ocaml_sqlite3_column", "ocaml_sqlite3_backup",
                 "ocaml_sqlite3_bind_parameter_name", "Val_string_option", "Val_rc")
    functions = {f["name"]: f for selector in selectors
                 for f in declarations(source, selector) if f["name"] in required}
    require(functions.keys() == required, f"missing definitions: {required - functions.keys()}")
    return functions


def mutants(source, functions):
    """Reparse an actual extra retain at each entry point in a temporary copy."""
    data = source.read_bytes()
    edits = []
    for op in ENTRIES:
        fn = functions["ocaml_sqlite3_" + op]
        body = fn["inner"][-1]
        last = body["inner"][-1]
        require(last["kind"] == "ReturnStmt", "missing final return in " + op)
        start = last["range"]["begin"]["offset"]
        end = body["range"]["end"]["offset"]
        require(data.startswith(b"return", start), "unexpected return in " + op)
        if op in ("backup_remaining_bc", "backup_pagecount_bc"):
            # The result is immediate. Leak the borrowed handle instead.
            edits.append((start, start, b"arc_retain_val(v_backup); "))
        else:
            value = data[start + len(b"return"):end]
            edits.append((start, end, b"value extra =" + value +
                          b"arc_retain_val(extra); return extra;\n"))
    for start, end, replacement in sorted(edits, reverse=True):
        data = data[:start] + replacement + data[end:]
    with TemporaryDirectory(prefix="sqlite3-ownership-") as tmp:
        copy = Path(tmp) / source.name
        copy.write_bytes(data)
        return definitions(copy)


def script(port):
    source = port / "sqlite3_stubs.c"
    bindings = (port / "sqlite3.ml").read_text()
    functions = definitions(source)
    broken = mutants(source, functions)
    smt = ["(set-logic QF_LIA)", "(declare-const block Int)",
           "(define-fun credit ((id Int)) Int (ite (= block id) 1 0))"]
    for i in range(1, 5):
        smt.extend([f"(declare-const arg{i} Int)", f"(assert (< arg{i} 0))"])
    for op, args in ENTRIES.items():
        entry = "ocaml_sqlite3_" + op
        require(f'"{entry}"' in bindings, "missing OCaml binding for " + entry)
        for kind, impl in (("proof", functions), ("witness", broken)):
            errors = [f"(distinct {credits(owned)} {credits(outgoing)})"
                      for owned, outgoing in paths(impl, entry, args)]
            require(errors, "no paths in " + entry)
            smt.extend(["(push 1)", "(assert (or " + " ".join(errors) + "))",
                        f"(check-sat) ; {kind} {entry}", "(pop 1)"])
    return "\n".join(smt) + "\n"


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--export", type=Path, help="also save the complete SMT input")
    args = parser.parse_args()
    source = script(PORT)
    if args.export:
        args.export.write_text(source)
    check(source)
