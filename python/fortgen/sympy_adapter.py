"""Direct SymPy -> FortGen kernel-IR adapter.

The adapter owns no symbolic algebra. SymPy constructs/simplifies expressions;
this module only lowers the supported scalar expression tree into the stable
fortgen.kernel_ir.v1 interchange consumed by the Fortran FortGen backend.
"""

from __future__ import annotations

from dataclasses import dataclass
import os
import shlex
import subprocess
import tempfile
from pathlib import Path
from typing import Mapping, Sequence


_FUNCTIONS = {
    "sin": "sin", "cos": "cos", "tan": "tan",
    "asin": "asin", "acos": "acos", "atan": "atan", "atan2": "atan2",
    "sinh": "sinh", "cosh": "cosh", "tanh": "tanh",
    "asinh": "asinh", "acosh": "acosh", "atanh": "atanh",
    "exp": "exp", "log": "log", "Abs": "abs",
    "erf": "erf", "erfc": "erfc", "gamma": "gamma", "loggamma": "loggamma",
    "besselj": "besselj", "bessely": "bessely",
    "besseli": "besseli", "besselk": "besselk",
    "elliptic_k": "elliptic_k", "elliptic_e": "elliptic_e",
    "Min": "Min", "Max": "Max",
}


@dataclass(frozen=True)
class _Node:
    kind: str
    operands: tuple[int, ...] = ()
    value: float | None = None
    name: str | None = None


class Kernel:
    def __init__(self, outputs, *, args=None, name="kernel", precision="real64"):
        import sympy as sp

        if isinstance(outputs, Mapping):
            pairs = list(outputs.items())
        else:
            pairs = [("result", sp.sympify(outputs))]
        if not pairs:
            raise ValueError("at least one output is required")
        self.name = str(name)
        self.precision = str(precision)
        self.outputs = [(str(k), sp.sympify(v)) for k, v in pairs]
        if args is None:
            symbols = set()
            for _, expr in self.outputs:
                symbols.update(expr.free_symbols)
            self.args = sorted(symbols, key=lambda s: str(s))
        else:
            self.args = [sp.sympify(a) for a in args]
            if not all(isinstance(a, sp.Symbol) for a in self.args):
                raise TypeError("args must contain SymPy Symbols")
        self._arg_names = {str(a) for a in self.args}
        if len(self._arg_names) != len(self.args):
            raise ValueError("argument names must be unique")

    def _lower(self):
        import sympy as sp

        nodes: list[_Node] = []
        cache = {}

        def add(node: _Node):
            nodes.append(node)
            return len(nodes)

        def visit(expr):
            expr = sp.sympify(expr)
            if expr in cache:
                return cache[expr]

            if isinstance(expr, sp.Symbol):
                if str(expr) not in self._arg_names:
                    raise ValueError(f"free symbol {expr} is not an input argument")
                idx = add(_Node("symbol", name=str(expr)))
            elif expr == sp.pi:
                idx = add(_Node("constant", name="pi"))
            elif expr == sp.E:
                idx = add(_Node("constant", name="e"))
            elif expr.is_Number:
                value = float(expr)
                if not (float("-inf") < value < float("inf")):
                    raise ValueError(f"non-finite numeric literal: {expr}")
                idx = add(_Node("literal", value=value))
            elif isinstance(expr, sp.Add):
                idx = add(_Node("add", tuple(visit(a) for a in expr.args)))
            elif isinstance(expr, sp.Mul):
                idx = add(_Node("mul", tuple(visit(a) for a in expr.args)))
            elif isinstance(expr, sp.Pow):
                idx = add(_Node("pow", (visit(expr.base), visit(expr.exp))))
            else:
                fname = expr.func.__name__
                canonical = _FUNCTIONS.get(fname)
                if canonical is None:
                    raise NotImplementedError(
                        f"SymPy function {fname} is outside fortgen.kernel_ir.v1"
                    )
                idx = add(_Node("function", tuple(visit(a) for a in expr.args),
                                    name=canonical))
            cache[expr] = idx
            return idx

        roots = [(name, visit(expr)) for name, expr in self.outputs]
        return nodes, roots

    def to_ir(self, *, target="fortran_cpu"):
        nodes, roots = self._lower()
        lines = [
            "fortgen.kernel_ir.v1",
            f"kernel {self.name}",
            f"precision {self.precision}",
            f"target {target}",
        ]
        lines.extend(f"arg {a}" for a in self.args)
        lines.extend(f"out {name} {root}" for name, root in roots)
        for i, node in enumerate(nodes, 1):
            if node.kind == "literal":
                lines.append(f"node {i} literal {node.value:.17e}")
            elif node.kind in {"symbol", "constant"}:
                lines.append(f"node {i} {node.kind} {node.name}")
            elif node.kind == "function":
                ops = " ".join(str(x) for x in node.operands)
                lines.append(
                    f"node {i} function {node.name} {len(node.operands)}"
                    + (f" {ops}" if ops else "")
                )
            else:
                ops = " ".join(str(x) for x in node.operands)
                lines.append(
                    f"node {i} {node.kind} {len(node.operands)}"
                    + (f" {ops}" if ops else "")
                )
        lines.append("end")
        return "\n".join(lines) + "\n"

    def vjp(self, name=None):
        """Reverse derivative as a kernel: the arguments, then `adj_<output>`
        per output, returning sum_j adj_j d(output_j)/d(arg_i) per argument."""
        import sympy as sp

        taken = set(self._arg_names) | {n for n, _ in self.outputs}
        adjoints = []
        for out_name, _ in self.outputs:
            adj = "adj_" + out_name
            while adj in taken:
                adj += "_"
            taken.add(adj)
            adjoints.append(sp.Symbol(adj, real=True))
        grads = {}
        for arg in self.args:
            out = "adj_" + str(arg)
            while out in grads or out in self._arg_names:
                out += "_"
            grads[out] = sp.Add(*(a*sp.diff(e, arg)
                                  for a, (_, e) in zip(adjoints, self.outputs)))
        return Kernel(grads, args=[*self.args, *adjoints],
                      name=name or self.name + "_vjp", precision=self.precision)

    def jvp(self, name=None):
        """Forward derivative as a kernel: the arguments, then `<argument>_d`
        per argument, returning sum_i d(output)/d(argument_i) <argument_i>_d
        per output, named `<output>_d`."""
        import sympy as sp

        taken = set(self._arg_names) | {n for n, _ in self.outputs}
        tangents = []
        for arg in self.args:
            tangent = str(arg) + "_d"
            while tangent in taken:
                tangent += "_"
            taken.add(tangent)
            tangents.append(sp.Symbol(tangent, real=True))
        outputs = {}
        for out_name, expression in self.outputs:
            out = out_name + "_d"
            while out in taken or out in outputs:
                out += "_"
            outputs[out] = sp.Add(*(t*sp.diff(expression, a)
                                    for a, t in zip(self.args, tangents)))
        return Kernel(outputs, args=[*self.args, *tangents],
                      name=name or self.name + "_jvp", precision=self.precision)

    def emit(self, backend="fortran"):
        targets = {"fortran": "fortran_cpu", "cuda": "cuda"}
        for framework in ("jax", "torch", "warp"):
            targets[framework] = targets[framework + "-grad"] = "default"
        if backend not in targets:
            raise ValueError("backend must be one of " + ", ".join(sorted(targets)))
        target = targets[backend]
        command = shlex.split(os.environ.get("FORTGEN_CODEGEN", "fortgen-codegen"))
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "kernel.fgir"
            path.write_text(self.to_ir(target=target), encoding="utf-8")
            inputs = [str(path)]
            if backend.endswith("-grad"):
                vjp_path = Path(td) / "vjp.fgir"
                vjp_path.write_text(self.vjp().to_ir(target=target), encoding="utf-8")
                inputs.append(str(vjp_path))
            proc = subprocess.run(
                [*command, backend, *inputs],
                check=False, text=True, capture_output=True
            )
        if proc.returncode:
            raise RuntimeError(proc.stderr.strip() or "fortgen-codegen failed")
        return proc.stdout

    def emit_fortran(self):
        return self.emit("fortran")

    def emit_cuda(self):
        return self.emit("cuda")

    def emit_warp(self, *, gradient=False):
        """Warp `@wp.func`. With `gradient`, also the `@wp.func_grad` built
        from the symbolic reverse derivative, which `wp.Tape` then uses."""
        return self.emit("warp-grad" if gradient else "warp")

    def emit_fortad_rule(self):
        """Fortran tangent and adjoint routines of the kernel for a fortad
        call rule, with the rule in the header; see `fortad-rule`."""
        command = shlex.split(os.environ.get("FORTGEN_CODEGEN", "fortgen-codegen"))
        with tempfile.TemporaryDirectory() as td:
            paths = []
            for label, kernel_ in (("kernel", self), ("jvp", self.jvp()),
                                   ("vjp", self.vjp())):
                path = Path(td)/f"{label}.fgir"
                path.write_text(kernel_.to_ir(target="default"), encoding="utf-8")
                paths.append(str(path))
            proc = subprocess.run([*command, "fortad-rule", *paths],
                                  check=False, text=True, capture_output=True)
        if proc.returncode:
            raise RuntimeError(proc.stderr.strip() or "fortgen-codegen failed")
        return proc.stdout

    def emit_jax(self, *, gradient=False):
        """`jax.numpy` function. With `gradient`, a `jax.custom_vjp` function
        whose reverse rule is the symbolic reverse derivative."""
        return self.emit("jax-grad" if gradient else "jax")

    def emit_torch(self, *, gradient=False):
        """Function of torch tensors. With `gradient`, it applies a
        `torch.autograd.Function` whose backward is the symbolic reverse
        derivative."""
        return self.emit("torch-grad" if gradient else "torch")


def kernel(outputs, *, args=None, name="kernel", precision="real64"):
    return Kernel(outputs, args=args, name=name, precision=precision)
