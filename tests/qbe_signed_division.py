"""Exercise the standalone QBE constant division pass on all targets."""

import re
import subprocess
import sys
import tempfile
from pathlib import Path

from integer_division import cases


def main(qbe, cc):
    divisors, dividends = cases(64)
    divisors = [d for d in divisors if abs(d) > 1 and abs(d) & (abs(d) - 1)]
    ssa, prototypes, checks = [], [], []
    for i, d in enumerate(divisors):
        for op, c_op in [("div", "/"), ("rem", "%")]:
            name = f"{op}_{i}"
            ssa.append(f"""export function l ${name}(l %x, l %keep) {{
@entry
    %result =l {op} %x, {d}
    %out =l xor %result, %keep
    ret %out
}}""")
            prototypes.append(f"extern int64_t {name}(int64_t, int64_t);")
            checks.append(f"assert({name}(x, x >> 1) == ((x {c_op} {d}LL) ^ (x >> 1)));")
    contents = [
        "#include <stdint.h>", "#include <assert.h>", *prototypes,
        "int main(void) {",
        "  int64_t inputs[] = {" + ", ".join(
            "INT64_MIN" if x == -(1 << 63) else f"{x}LL" for x in dividends) + "};",
        "  for (unsigned i = 0; i < sizeof(inputs)/sizeof(*inputs); i++) {",
        "    int64_t x = inputs[i];", *checks, "  }", "  return 0;", "}",
    ]
    target_ops = {
        "arm64": "smulh", "arm64_apple": "smulh",
        "amd64_sysv": "imulq", "amd64_apple": "imulq", "amd64_win": "imulq",
        "rv64": "mulh",
    }
    with tempfile.TemporaryDirectory(prefix="qbe-signed-division-") as tmp:
        root = Path(tmp)
        il = root / "division.ssa"
        il.write_text("\n".join(ssa))
        c = root / "check.c"
        c.write_text("\n".join(contents))
        for target, multiply in target_ops.items():
            asm = subprocess.check_output([qbe, "-t", target, il], text=True, timeout=30)
            if re.search(r"^\s*(sdiv|idivq|div|rem)\s", asm, re.MULTILINE):
                raise AssertionError(f"{target} uses hardware division for literal divisors")
            if not re.search(rf"^\s*{multiply}\s", asm, re.MULTILINE):
                raise AssertionError(f"{target} is missing high-half multiply")
            if target.startswith("arm64") and not re.search(
                r"^\s*lsr\s+[^\n]+, #63$", asm, re.MULTILINE
            ):
                raise AssertionError(f"{target} loads the literal sign shift into a register")
        native = root / "native.s"
        subprocess.run([qbe, "-o", native, il], check=True, timeout=30)
        exe = root / "check"
        subprocess.run([cc, "-O1", c, native, "-o", exe], check=True, timeout=30)
        subprocess.run([exe], check=True, timeout=30)
    print(f"six QBE targets, {len(checks) * len(dividends)} native arithmetic checks")


if __name__ == "__main__":
    main(*sys.argv[1:])
