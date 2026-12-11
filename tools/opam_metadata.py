"""Read opam's normalized metadata and evaluate it against fixed package pins."""

from dataclasses import dataclass
from functools import cache
from itertools import product
from pathlib import Path
import operator
import re
import subprocess


class ImportError(ValueError):
    pass


FIELDS = (
    "name version license synopsis depends depopts conflicts conflict-class patches available "
    "substs depexts extra-files pin-depends url.src url.checksum"
).split()


def read(path: Path):
    result = subprocess.run(
        ["opam", "show", "--just-file", "--no-lint", "--strict", "--normalise",
         "--field=" + ",".join(FIELDS), str(path)],
        capture_output=True, text=True, timeout=30,
    )
    if result.returncode:
        raise ImportError(f"{path}: {result.stderr.strip() or 'cannot parse opam metadata'}")
    fields = {}
    for line in result.stdout.splitlines():
        name, _, value = line.partition(":")
        if name in FIELDS:
            fields[name] = value.strip()
    return fields


@dataclass(frozen=True)
class Quoted:
    value: str


@dataclass(frozen=True)
class Variable:
    name: str


@dataclass(frozen=True)
class Operation:
    op: str
    args: tuple


@dataclass(frozen=True)
class Item:
    name: str
    condition: object
    written: str


TOKEN = re.compile(r'\s*("(?:\\.|[^"\\])*"|>=|<=|!=|[=><!&|?()\[\]{}]|[\w:.+~-]+)')
ESCAPE = re.compile(r"\\(\d{3}|x[0-9a-fA-F]{2}|.)")
COMPARISONS = {
    "=": operator.eq, "!=": operator.ne, "<": operator.lt, "<=": operator.le,
    ">": operator.gt, ">=": operator.ge,
}
SELECTED_VERSION = Variable("")


def unescape(match):
    code = match[1]
    if len(code) == 3:
        return chr(int(code[1:], 16) if code.startswith("x") else int(code))
    return {"n": "\n", "r": "\r", "t": "\t", "b": "\b"}.get(code, code)


class Parser:
    def __init__(self, text):
        self.tokens = []
        self.index = 0
        pos = 0
        while pos < len(text):
            token = TOKEN.match(text, pos)
            if token is None:
                raise ImportError(f"unsupported opam syntax near {text[pos:]!r}")
            self.tokens.append(token[1])
            pos = token.end()

    def peek(self):
        return self.tokens[self.index] if self.index < len(self.tokens) else None

    def take(self):
        token = self.peek()
        if token is None:
            raise ImportError("unexpected end of opam expression")
        self.index += 1
        return token

    def accept(self, token):
        if self.peek() == token:
            self.take()
            return True
        return False

    def expect(self, token):
        if not self.accept(token):
            raise ImportError(f"expected {token!r}, found {self.peek()!r}")

    def quoted(self):
        token = self.take()
        if not token.startswith('"'):
            raise ImportError(f"expected an opam string, found {token!r}")
        return ESCAPE.sub(unescape, token[1:-1])

    def operand(self):
        if (token := self.peek()) is not None and token.startswith('"'):
            return Quoted(self.quoted())
        token = self.take()
        if token == "true":
            return True
        if token == "false":
            return False
        if token[0].isdigit() or (token[0] == "-" and token[1:].isdigit()):
            return Quoted(token)
        if token[0].isalpha() or token[0] == "_":
            return Variable(token)
        raise ImportError(f"expected a filter value, found {token!r}")

    def predicate(self):
        token = self.peek()
        if token in ("!", "?"):
            return Operation(self.take(), (self.predicate(),))
        if self.accept("("):
            result = self.logic(self.predicate)
            self.expect(")")
            return result
        if token in COMPARISONS:
            return Operation(self.take(), (SELECTED_VERSION, self.operand()))
        left = self.operand()
        if self.peek() in COMPARISONS:
            return Operation(self.take(), (left, self.operand()))
        return left

    def item(self):
        if self.accept("("):
            result = self.logic(self.item)
            self.expect(")")
            return result
        name = self.quoted()
        condition, written = True, ""
        if self.accept("{"):
            start = self.index
            condition = self.logic(self.predicate)
            written = " ".join(self.tokens[start:self.index])
            self.expect("}")
        return Item(name, condition, written)

    def logic(self, atom):
        def conjunction():
            return self.chain(atom, "&")
        return self.chain(conjunction, "|")

    def chain(self, operand, op):
        args = [operand()]
        while self.accept(op):
            args.append(operand())
        return args[0] if len(args) == 1 else Operation(op, tuple(args))

    def sequence(self, element):
        bracketed = self.accept("[")
        values = []
        while self.peek() is not None and not (bracketed and self.peek() == "]"):
            values.append(element())
        if bracketed:
            self.expect("]")
        if self.peek() is not None:
            raise ImportError(f"unexpected token {self.peek()!r}")
        return values


def strings(text):
    parser = Parser(text)
    return parser.sequence(parser.quoted)


def items(text):
    parser = Parser(text)
    return parser.sequence(lambda: parser.logic(parser.item))


@cache
def compare_versions(left, right):
    if left == right:
        return 0
    result = subprocess.run(
        ["opam", "admin", "compare-versions", "--", left, right],
        capture_output=True, text=True, timeout=30,
    )
    if result.returncode:
        raise ImportError(f"cannot compare opam versions {left!r} and {right!r}: {result.stderr.strip()}")
    return {"<": -1, "=": 0, ">": 1}[result.stdout[len(left) + 1]]


def filter_value(expression, env, selected=None):
    match expression:
        case Variable("") if selected is None:
            return SELECTED_VERSION
        case Variable(""):
            return selected
        case Variable(name):
            if name not in env:
                raise ImportError(f"unsupported opam variable {name!r}; set it with --var {name}=VALUE")
            return env[name]
        case Quoted(value):
            return value
        case Operation("?", (Variable(name),)):
            return name in env
        case Operation("!", (child,)):
            value = filter_value(child, env, selected)
            return not value if isinstance(value, bool) else Operation("!", (value,))
        case Operation(("&" | "|") as op, args):
            # True absorbs disjunction and false absorbs conjunction.
            absorbing = op == "|"
            remaining = []
            for child in args:
                value = filter_value(child, env, selected)
                if value is absorbing:
                    return absorbing
                if value is not (not absorbing):
                    remaining.append(value)
            return Operation(op, tuple(remaining)) if remaining else not absorbing
        case Operation(op, (left, right)) if op in COMPARISONS:
            left = filter_value(left, env, selected)
            right = filter_value(right, env, selected)
            if left is SELECTED_VERSION or right is SELECTED_VERSION:
                return Operation(op, (left, right))
            return COMPARISONS[op](compare_versions(str(left).lower() if isinstance(left, bool) else left,
                                                   str(right).lower() if isinstance(right, bool) else right), 0)
        case bool():
            return expression
        case _:
            raise ImportError("expected an opam filter")


def evaluate(item, env, selected=None):
    value = filter_value(item.condition, env, selected)
    if isinstance(value, str):
        raise ImportError(f"{item.name}: expected a boolean in {{{item.written}}}")
    if isinstance(value, Operation) and selected is not None:
        raise ImportError(f"{item.name}: cannot evaluate {{{item.written}}}")
    return value


def alternatives(formula, env, select):
    """Return None for an omitted filter, or possible dependency sets with failures."""
    if isinstance(formula, Item):
        if evaluate(formula, env) is False:
            return None, []
        return select(formula)
    children = [alternatives(child, env, select) for child in formula.args]
    active = [choices for choices, _ in children if choices is not None]
    failures = [failure for _, errors in children for failure in errors]
    if not active:
        return None, []
    if formula.op == "|":
        return [choice for choices in active for choice in choices], failures
    return [frozenset.union(*choices) for choices in product(*active)], failures


def all_choices(expressions, env, select):
    result, failures = alternatives(Operation("&", tuple(expressions)), env, select)
    return ([frozenset()] if result is None else result), failures


def flat_items(expressions):
    for expr in expressions:
        if isinstance(expr, Item):
            yield expr
        else:
            yield from flat_items(expr.args)
