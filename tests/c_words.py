"""Lower integer helpers from Clang's typed AST to SMT-LIB.

Accept initialized locals, guarded returns, a division trap, fixed table
searches and bounded byte folds. Keep C promotions and casts, and emit
path-sensitive checks for arithmetic, shift counts and array indices.
"""
import json
import os
from pathlib import Path
import re
import subprocess


ROOT = Path(__file__).resolve().parents[1]


def declarations(path, selector, *, embedded=False, include_dirs=()):
    target = ["-target", "arm-none-eabi", "-ffreestanding"] if embedded else []
    cmd = [os.environ.get("CLANG") or "clang", "-x", "c", "-std=c11", "-Iruntime",
           *(f"-I{directory}" for directory in include_dirs), *target,
           "-fsyntax-only", "-Xclang", "-ast-dump=json",
           "-Xclang", "-ast-dump-filter", "-Xclang", selector, path]
    result = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=30)
    if result.returncode:
        raise SystemExit(result.stderr)
    decoder = json.JSONDecoder()
    # Clang writes one JSON object per matching declaration.
    source = result.stdout.strip()
    while source:
        node, end = decoder.raw_decode(source)
        source = source[end:].lstrip()
        if node["kind"] == "VarDecl" or (node["kind"] == "FunctionDecl" and any(
                child["kind"] == "CompoundStmt" for child in node.get("inner", []))):
            yield node


def table(var):
    """A fully initialized static array of unsigned literal constants."""
    name = var["name"]
    init, = var["inner"]
    shape = re.fullmatch(r"const uint(8|32)_t\[(\d+)\]", var["type"]["qualType"])
    if not shape or var.get("storageClass") != "static" or init["kind"] != "InitListExpr":
        raise ValueError(f"{name}: expected a constant lookup table")
    width, length = map(int, shape.groups())
    if len(init["inner"]) != length:
        raise ValueError(f"{name}: missing table entries")
    entries = []
    for item in init["inner"]:
        if item.get("castKind") == "IntegralCast":
            item, = item["inner"]
        if item["kind"] != "IntegerLiteral" or not 0 <= int(item["value"]) < 1 << width:
            raise ValueError(f"{name}: unsupported initializer")
        entries.append(f"(_ bv{item['value']} {width})")
    value = f"(_ bv0 {width})"  # Out-of-range accesses fail the _ok predicate.
    for i, entry in enumerate(entries):
        value = f"(ite (= i (_ bv{i} 32)) {entry} {value})"
    return f"(define-fun {name} ((i (_ BitVec 32))) (_ BitVec {width}) {value})\n", entries


def table_search(stmt, limit):
    """Unroll for (int i = FIRST; i < END; i++) with a single guarded return."""
    init, test, step, body = [child for child in stmt["inner"] if child]
    var, = init["inner"]
    first, = var["inner"]
    load, end = test["inner"]
    left, = load["inner"]
    right, = step["inner"]
    branch, = body["inner"]
    if not (init["kind"] == "DeclStmt" and var["kind"] == "VarDecl"
            and var["type"]["qualType"] == "int" and "storageClass" not in var
            and first["kind"] == end["kind"] == "IntegerLiteral"
            and first["type"]["qualType"] == end["type"]["qualType"] == "int"
            and test["kind"] == "BinaryOperator" and test["opcode"] == "<"
            and load.get("castKind") == "LValueToRValue"
            and step["kind"] == "UnaryOperator" and step["opcode"] == "++"
            and left["kind"] == right["kind"] == "DeclRefExpr"
            and left["referencedDecl"]["id"] == var["id"] == right["referencedDecl"]["id"]
            and body["kind"] == "CompoundStmt" and int(end["value"]) <= limit):
        raise ValueError("expected a fixed, ascending table search")
    return var["id"], range(int(first["value"]), int(end["value"])), branch


def lower(function, callees, tables, *, embedded=False, trapping=False, project=None,
          byte_window=0):
    # The native runtime is LP64 and the embedded target is ARM ILP32.
    widths = {"char": 8, "short": 16, "int": 32, "long": 32 if embedded else 64, "long long": 64}

    def integer(node):
        ty = node["type"]
        name = ty.get("desugaredQualType", ty["qualType"]).removeprefix("const ")
        if name in ("_Bool", "bool"):
            return 1, False
        return widths[name.removeprefix("unsigned ")], not name.startswith("unsigned ")

    def resize(value, source, width):
        bits, signed = integer(source)
        if bits == width:
            return value
        if bits > width:
            return f"((_ extract {width-1} 0) {value})"
        extend = "sign_extend" if signed else "zero_extend"
        return f"((_ {extend} {width-bits}) {value})"

    # A C comparison yields the integer 0 or 1, but in a conditional its
    # original Boolean expression suffices. Expanding every repeated test
    # as (distinct (ite test 1 0) 0) overwhelms Z3 4.8's macro parser.
    predicates = {}

    def truth(value, operand):
        if value in predicates:
            return predicates[value]
        return f"(distinct {value} (_ bv0 {integer(operand)[0]}))"

    name = function["name"]
    *params, body = function["inner"]
    if body["kind"] != "CompoundStmt" or any(p["kind"] != "ParmVarDecl" for p in params):
        raise ValueError(f"{name}: expected a function with scalar parameters")
    if project == "guard":
        # Translate only the initial rejection condition of a memory allocator.
        # The other arguments and the allocation itself stay outside the model.
        guard = body["inner"][0]
        ret, reject = guard["inner"]
        if (guard["kind"] != "IfStmt" or reject["kind"] != "CompoundStmt"
                or reject["inner"][-1]["kind"] != "ReturnStmt"):
            raise ValueError(f"{name}: expected an initial guard with an early return")
        name += "_reject"
        params = params[:1]
        statements = []
    elif project == "word":
        # Translate the initialized word before byte swapping and copying.
        # The destination pointer may not appear in the integer expression.
        first = body["inner"][0]
        var, = first["inner"]
        if (params[0]["type"]["qualType"] != "void *" or first["kind"] != "DeclStmt"
                or var["kind"] != "VarDecl" or "storageClass" in var
                or integer(var) != (64, False)):
            raise ValueError(f"{name}: expected a local unsigned 64-bit word")
        ret, = var["inner"]
        name += "_word"
        params = params[1:]
        statements = []
    elif project is None:
        *statements, last = body["inner"]
        if last["kind"] != "ReturnStmt":
            raise ValueError(f"{name}: expected a final return")
        ret, = last["inner"]
    else:
        raise ValueError(f"{name}: unknown projection {project}")
    if byte_window:
        # A byte string and its logical length. Model only its first N bytes
        # and prove each read is inside BOTH the string and the window.
        if (len(params) != 2 or params[0]["type"]["qualType"] != "const uint8_t *"
                or integer(params[1]) != (64, False)):
            raise ValueError(f"{name}: expected a byte pointer and length")
        args = f"(a0 (_ BitVec {8 * byte_window})) (a1 (_ BitVec 64))"
    else:
        args = " ".join(f"(a{i} (_ BitVec {integer(p)[0]}))" for i, p in enumerate(params))
    names = {p["id"]: f"a{i}" for i, p in enumerate(params)}
    tables = tables.copy()
    constants = []
    bindings = []
    safety = []

    def expr(node, path="true"):
        kind = node["kind"]
        children = node.get("inner", [])
        width, signed = integer(node)
        zero = f"(_ bv0 {width})"

        def flag(test):
            value = f"(ite {test} (_ bv1 {width}) {zero})"
            predicates[value] = test
            return value

        def require(condition):
            safety.append(f"(=> {path} {condition})")

        if kind == "IntegerLiteral":
            return f"(_ bv{int(node['value'])} {width})"
        if kind == "UnaryExprOrTypeTraitExpr" and node["name"] == "sizeof" and "argType" in node:
            if node["argType"]["qualType"] == "ArcHeader":
                # The public ABI pins this size with a _Static_assert in arc.h.
                return f"(_ bv16 {width})"
            bits, _ = integer({"type": node["argType"]})
            return f"(_ bv{(bits + 7) // 8} {width})"
        if kind == "DeclRefExpr":
            return names[node["referencedDecl"]["id"]]
        if kind == "ArraySubscriptExpr":
            base, index = children
            ref, = base["inner"]
            if (byte_window and base.get("castKind") == "LValueToRValue"
                    and ref["kind"] == "DeclRefExpr"
                    and ref["referencedDecl"]["id"] == params[0]["id"]):
                literal = re.fullmatch(r"\(_ bv(\d+) (?:32|64)\)", expr(index, path))
                if not literal or int(literal[1]) >= byte_window:
                    raise ValueError(f"{name}: expected a fixed index within the byte window")
                i = int(literal[1])
                require(f"(bvult (_ bv{i} 64) a1)")
                low = 8 * (byte_window - i - 1)
                return f"((_ extract {low+7} {low}) a0)"
            if (base.get("castKind") != "ArrayToPointerDecay" or ref["kind"] != "DeclRefExpr"
                    or integer(index)[0] != 32):
                raise ValueError(f"{name}: expected a direct table lookup")
            key = ref["referencedDecl"]["name"]
            entries = tables[key]
            i = expr(index, path)
            require(f"(bvult {i} (_ bv{len(entries)} 32))")
            # Unrolled literal indices need no symbolic lookup. Re-expanding
            # these tables in every later branch stalls Z3 4.8's parser.
            literal = re.fullmatch(r"\(_ bv(\d+) 32\)", i)
            if literal and int(literal[1]) < len(entries):
                return entries[int(literal[1])]
            return f"({key} {i})"
        if kind == "ParenExpr":
            return expr(children[0], path)
        if kind in ("ImplicitCastExpr", "CStyleCastExpr"):
            child, = children
            x = expr(child, path)
            if node["castKind"] == "IntegralToBoolean":
                return flag(truth(x, child))
            if node["castKind"] in ("NoOp", "LValueToRValue", "IntegralCast"):
                return resize(x, child, width)
        if kind == "CallExpr":
            callee, *actuals = children
            if callee.get("castKind") == "FunctionToPointerDecay":
                ref = callee["inner"][0]["referencedDecl"]
                if ref["kind"] == "FunctionDecl" and ref["name"] in callees:
                    values = " ".join(expr(c, path) for c in actuals)
                    require(f"({ref['name']}_ok {values})")
                    return f"({ref['name']} {values})"
        if kind == "ConditionalOperator":
            cond, yes, no = children
            test = truth(expr(cond, path), cond)
            a = expr(yes, f"(and {path} {test})")
            b = expr(no, f"(and {path} (not {test}))")
            return f"(ite {test} {a} {b})"
        if kind == "UnaryOperator":
            x = expr(children[0], path)
            if node["opcode"] == "!":
                return flag(f"(not {truth(x, children[0])})")
            if node["opcode"] == "~":
                return f"(bvnot {x})"
            if node["opcode"] == "-":
                if signed:
                    require(f"(distinct {x} (_ bv{1 << (width-1)} {width}))")
                return f"(bvneg {x})"
        if kind == "BinaryOperator":
            left, right = children
            x = expr(left, path)
            op = node["opcode"]
            if op in ("&&", "||"):
                test = truth(x, left)
                live = test if op == "&&" else f"(not {test})"
                y = expr(right, f"(and {path} {live})")
                return flag(f"({'and' if op == '&&' else 'or'} {test} {truth(y, right)})")
            y = expr(right, path)
            if op in ("==", "!="):
                return flag(f"({'=' if op == '==' else 'distinct'} {x} {y})")
            if op in ("<", ">", "<=", ">="):
                sense = "s" if integer(left)[1] else "u"
                relation = {"<": "lt", ">": "gt", "<=": "le", ">=": "ge"}[op]
                return flag(f"(bv{sense}{relation} {x} {y})")
            if op in ("<<", ">>"):
                shift = "bvshl" if op == "<<" else "bvashr" if signed else "bvlshr"
                require(f"(bvult {y} (_ bv{width} {integer(right)[0]}))")
                amount = resize(y, right, width)
                value = f"({shift} {x} {amount})"
                if op == "<<" and signed:
                    require(f"(and (bvsge {x} {zero}) (bvsge {value} {zero}) "
                            f"(= (bvlshr {value} {amount}) {x}))")
                return value
            if op in ("/", "%"):
                require(f"(distinct {y} {zero})")
                if not signed:
                    return f"({'bvudiv' if op == '/' else 'bvurem'} {x} {y})"
                require(f"(not (and (= {x} (_ bv{1 << (width-1)} {width})) "
                        f"(= {y} (bvnot {zero}))))")
                return f"({'bvsdiv' if op == '/' else 'bvsrem'} {x} {y})"
            code = {"+": "bvadd", "-": "bvsub", "*": "bvmul",
                    "&": "bvand", "|": "bvor", "^": "bvxor"}.get(op)
            if code:
                value = f"({code} {x} {y})"
                if signed and op in ("+", "-", "*"):
                    extra = width if op == "*" else 1
                    require(f"(= ((_ sign_extend {extra}) {value}) "
                            f"({code} ((_ sign_extend {extra}) {x}) ((_ sign_extend {extra}) {y})))")
                return value
        raise ValueError(f"{name}: unsupported {kind} {node.get('opcode', node.get('castKind', ''))}")

    cases = []

    def guarded_return(stmt, path):
        condition, action = stmt["inner"]
        if stmt["kind"] != "IfStmt" or action["kind"] != "ReturnStmt":
            raise ValueError(f"{name}: expected a guarded return")
        value, = action["inner"]
        test = truth(expr(condition, path), condition)
        cases.append((test, expr(value, f"(and {path} {test})")))
        return f"(and {path} (not {test}))"

    def byte_fold(stmt, path):
        """Unroll a size_t counter and a single accumulator assignment."""
        init, test, step, body = [child for child in stmt["inner"] if child]
        counter, = init["inner"]
        first, = counter["inner"]
        if first.get("castKind") == "IntegralCast":
            first, = first["inner"]
        inc, = step["inner"]
        lhs, rhs = body["inner"]
        if not (init["kind"] == "DeclStmt" and counter["kind"] == "VarDecl"
                and "storageClass" not in counter and integer(counter) == (64, False)
                and first["kind"] == "IntegerLiteral" and 0 <= int(first["value"]) <= byte_window
                and step["kind"] == "UnaryOperator" and step["opcode"] == "++"
                and inc["kind"] == "DeclRefExpr" and inc["referencedDecl"]["id"] == counter["id"]
                and body["kind"] == "BinaryOperator" and body["opcode"] == "="
                and lhs["kind"] == "DeclRefExpr" and lhs["referencedDecl"]["kind"] == "VarDecl"
                and lhs["referencedDecl"]["id"] in names):
            raise ValueError(f"{name}: expected an ascending loop with one assignment")
        acc = lhs["referencedDecl"]["id"]
        result = names[acc]
        for index in range(int(first["value"]), byte_window + 1):
            names[counter["id"]] = f"(_ bv{index} 64)"
            live = f"(and {path} {truth(expr(test, path), test)})"
            if index == byte_window:
                # The bound is a proof obligation, never an assumption.
                safety.append(f"(not {live})")
                break
            path = f"live{len(bindings)}"
            bindings.append(f"(let (({path} {live})) ")
            value = expr(rhs, path)
            new = f"acc{len(bindings)}"
            # A live iteration implies all previous ones ran. Select the
            # last live value once, avoiding exponential macro expansion
            # of the previous accumulator in both branches on Z3 4.8.
            bindings.append(f"(let (({new} {value})) ")
            result = f"(ite {path} {new} {result})"
            names[acc] = new
        names[acc] = result
        del names[counter["id"]]

    if trapping:
        guard = statements.pop()
        cond, call = guard["inner"]
        callee, = call["inner"]
        ref, = callee["inner"]
        if (guard["kind"] != "IfStmt" or call["kind"] != "CallExpr"
                or callee.get("castKind") != "BuiltinFnToFnPtr"
                or ref["kind"] != "DeclRefExpr" or ref["referencedDecl"]["name"] != "__builtin_trap"):
            raise ValueError(f"{name}: expected a conditional __builtin_trap")
    path = "true"
    for i, stmt in enumerate(statements):
        if stmt["kind"] == "IfStmt" and not trapping:
            path = guarded_return(stmt, path)
            continue
        if stmt["kind"] == "ForStmt" and not trapping:
            if byte_window:
                byte_fold(stmt, path)
                continue
            ident, indices, branch = table_search(stmt, max(map(len, tables.values())))
            for index in indices:
                names[ident] = f"(_ bv{index} 32)"
                path = guarded_return(branch, path)
            continue
        if stmt["kind"] != "DeclStmt":
            raise ValueError(f"{name}: expected an initialized local")
        var, = stmt["inner"]
        if var["kind"] == "VarDecl" and var.get("storageClass") == "static":
            code, tables[var["name"]] = table(var)
            constants.append(code)
            continue
        if var["kind"] != "VarDecl" or "storageClass" in var:
            raise ValueError(f"{name}: unsupported local")
        init, = var["inner"]
        bindings.append(f"(let ((t{i} {expr(init, path)})) ")
        names[var["id"]] = f"t{i}"
    start, end = "".join(bindings), ")" * len(bindings)
    trap = truth(expr(cond), cond) if trapping else "false"
    result = expr(ret, f"(not {trap})" if trapping else path)
    for test, value in reversed(cases):
        result = f"(ite {test} {value} {result})"
    ok = "(and " + " ".join(safety) + ")" if safety else "true"
    guard_def = f"(define-fun {name}_trap ({args}) Bool {start}{trap}{end})\n" if trapping else ""
    return ("".join(constants) + guard_def +
            f"(define-fun {name} ({args}) (_ BitVec {integer(ret)[0]}) {start}{result}{end})\n"
            f"(define-fun {name}_ok ({args}) Bool {start}{ok}{end})\n")
