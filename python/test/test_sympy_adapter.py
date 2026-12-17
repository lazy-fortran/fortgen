import sympy as sp
from fortgen import kernel
import math
import shutil
import subprocess
import pytest


def test_sympy_ir_is_stable_and_codegen_round_trips():
    x, y = sp.symbols("x y", real=True)
    k = kernel({"f": sp.sin(x + y) + (x + y) ** 2},
               args=[x, y], name="sympy_demo")
    text = k.to_ir()
    assert text.startswith("fortgen.kernel_ir.v1\n")
    assert "kernel sympy_demo" in text
    assert "function sin" in text
    # Structural memoisation gives one shared x+y node used by both consumers.
    add_lines = [line for line in text.splitlines() if " add " in line]
    assert len(add_lines) >= 2  # root addition plus shared x+y
    source = k.emit_fortran()
    assert "subroutine sympy_demo" in source
    assert "sin(" in source
    cuda = k.emit_cuda()
    assert "__device__" in cuda


def test_sympy_emission_compiles_and_matches_independent_values(tmp_path):
    compiler = shutil.which("gfortran")
    if compiler is None:
        pytest.skip("gfortran unavailable for compiled frontend oracle")
    x, y = sp.symbols("x y", real=True)
    expression = sp.sin(x*y)/(1 + x**2)
    source = kernel({"f": expression}, args=[x, y], name="frontend_fixture")
    leaf = tmp_path / "leaf.f90"
    leaf.write_text(source.emit_fortran())
    driver = tmp_path / "driver.f90"
    driver.write_text('''program driver
use, intrinsic :: iso_fortran_env, only: real64
implicit none
real(real64) :: x, y, f
integer :: i
do i=-8,8
    x=real(i,real64)/4.0_real64
    y=real(3-i,real64)/8.0_real64
    call frontend_fixture(x,y,f)
    write(*,'(3(es25.16,1x))') x,y,f
end do
end program driver
''')
    executable = tmp_path / "fixture"
    subprocess.run([compiler, "-O2", "-fno-fast-math", str(leaf),
                    str(driver), "-o", str(executable)], check=True)
    rows = subprocess.check_output([str(executable)], text=True).splitlines()
    assert len(rows) == 17
    for row in rows:
        xv, yv, actual = map(float, row.split())
        expected = math.sin(xv*yv)/(1 + xv*xv)
        assert math.isclose(actual, expected, rel_tol=2e-14, abs_tol=2e-14)


@pytest.mark.parametrize("gradient", [False, True])
def test_sympy_to_warp_values_and_tape_gradient(tmp_path, gradient):
    wp = pytest.importorskip("warp")
    np = pytest.importorskip("numpy")
    import importlib.util

    x, y = sp.symbols("x y", real=True)
    expression = sp.sin(x*y)/(1 + x**2) + sp.exp(-y)*x**3
    source = kernel({"f": expression}, args=[x, y],
                    name="warp_fixture").emit_warp(gradient=gradient)
    assert ("@wp.func_grad(warp_fixture)" in source) == gradient
    # Warp reads kernel source with inspect, so the leaf lives in a file.
    path = tmp_path / "warp_fixture.py"
    path.write_text(source + '''

@wp.kernel
def run(xs: wp.array(dtype=wp.float64), ys: wp.array(dtype=wp.float64),
        out: wp.array(dtype=wp.float64)):
    i = wp.tid()
    out[i] = warp_fixture(xs[i], ys[i])
''')
    spec = importlib.util.spec_from_file_location(f"warp_fixture_{gradient}", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    xv = np.array([-1.25, 0.5, 2.0])
    yv = np.array([0.75, -0.5, 1.5])
    xs = wp.array(xv, dtype=wp.float64, requires_grad=True)
    ys = wp.array(yv, dtype=wp.float64, requires_grad=True)
    out = wp.zeros(3, dtype=wp.float64, requires_grad=True)
    with wp.Tape() as tape:
        wp.launch(module.run, dim=3, inputs=[xs, ys], outputs=[out])
    tape.backward(grads={out: wp.array(np.ones(3), dtype=wp.float64)})

    f = sp.lambdify((x, y), expression, "math")
    fx = sp.lambdify((x, y), sp.diff(expression, x), "math")
    fy = sp.lambdify((x, y), sp.diff(expression, y), "math")
    for i in range(3):
        for got, want in ((out.numpy()[i], f(xv[i], yv[i])),
                          (xs.grad.numpy()[i], fx(xv[i], yv[i])),
                          (ys.grad.numpy()[i], fy(xv[i], yv[i]))):
            assert math.isclose(got, want, rel_tol=1e-14, abs_tol=1e-14)


def _fixture():
    x, y = sp.symbols("x y", real=True)
    expression = sp.sin(x*y)/(1 + x**2) + sp.exp(-y)*x**3
    return x, y, expression


@pytest.mark.parametrize("gradient", [False, True])
def test_sympy_to_jax_values_and_gradient(gradient):
    jax = pytest.importorskip("jax")
    jnp = pytest.importorskip("jax.numpy")

    x, y, expression = _fixture()
    source = kernel({"f": expression}, args=[x, y],
                    name="jax_fixture").emit_jax(gradient=gradient)
    assert ("@jax.custom_vjp" in source) == gradient
    namespace = {}
    exec(compile(source, "jax_fixture.py", "exec"), namespace)
    leaf = namespace["jax_fixture"]
    xv = jnp.array([-1.25, 0.5, 2.0])
    yv = jnp.array([0.75, -0.5, 1.5])
    gx, gy = jax.vmap(jax.grad(leaf, argnums=(0, 1)))(xv, yv)
    f = sp.lambdify((x, y), expression, "math")
    fx = sp.lambdify((x, y), sp.diff(expression, x), "math")
    fy = sp.lambdify((x, y), sp.diff(expression, y), "math")
    values = leaf(xv, yv)
    for i in range(3):
        a, b = float(xv[i]), float(yv[i])
        for got, want in ((values[i], f(a, b)), (gx[i], fx(a, b)), (gy[i], fy(a, b))):
            assert math.isclose(float(got.detach()) if hasattr(got, "detach") else float(got),
                                want, rel_tol=1e-14, abs_tol=1e-14)


@pytest.mark.parametrize("gradient", [False, True])
def test_sympy_to_torch_values_and_gradient(gradient):
    torch = pytest.importorskip("torch")

    x, y, expression = _fixture()
    source = kernel({"f": expression}, args=[x, y],
                    name="torch_fixture").emit_torch(gradient=gradient)
    assert ("torch.autograd.Function" in source) == gradient
    namespace = {}
    exec(compile(source, "torch_fixture.py", "exec"), namespace)
    leaf = namespace["torch_fixture"]
    xs = torch.tensor([-1.25, 0.5, 2.0], dtype=torch.float64, requires_grad=True)
    ys = torch.tensor([0.75, -0.5, 1.5], dtype=torch.float64, requires_grad=True)
    values = leaf(xs, ys)
    values.sum().backward()
    f = sp.lambdify((x, y), expression, "math")
    fx = sp.lambdify((x, y), sp.diff(expression, x), "math")
    fy = sp.lambdify((x, y), sp.diff(expression, y), "math")
    for i in range(3):
        a, b = float(xs[i].detach()), float(ys[i].detach())
        for got, want in ((values[i], f(a, b)), (xs.grad[i], fx(a, b)),
                          (ys.grad[i], fy(a, b))):
            assert math.isclose(float(got.detach()) if hasattr(got, "detach") else float(got),
                                want, rel_tol=1e-14, abs_tol=1e-14)


def test_sympy_fortad_rule_compiles_and_matches_diff(tmp_path):
    compiler = shutil.which("gfortran")
    if not compiler:
        pytest.skip("gfortran is not installed")
    x, y, expression = _fixture()
    k = kernel({"f": expression}, args=[x, y], name="rule_fixture")
    rule = k.emit_fortad_rule()
    assert "fortad --call-rule 'rule_fixture:in,in,out:call rule_fixture_jvp($1, $2, $1d, $2d, $3d)" in rule
    (tmp_path/"rule.f90").write_text(rule)
    (tmp_path/"driver.f90").write_text(
        "program driver\n"
        "    implicit none\n"
        "    real(8) :: fd, ax, ay\n"
        "    external :: rule_fixture_jvp, rule_fixture_adjoint\n"
        "    call rule_fixture_jvp(0.75d0, -0.5d0, 1.0d0, 0.0d0, fd)\n"
        "    ax = 1.0d0; ay = 2.0d0\n"
        "    call rule_fixture_adjoint(0.75d0, -0.5d0, 1.0d0, ax, ay)\n"
        "    print '(3es25.17)', fd, ax, ay\n"
        "end program driver\n")
    subprocess.run([compiler, "-O2", "-fno-fast-math", str(tmp_path/"rule.f90"),
                    str(tmp_path/"driver.f90"), "-o", str(tmp_path/"run")], check=True)
    fd, ax, ay = map(float, subprocess.check_output([str(tmp_path/"run")], text=True).split())
    fx = float(sp.diff(expression, x).subs({x: 0.75, y: -0.5}))
    fy = float(sp.diff(expression, y).subs({x: 0.75, y: -0.5}))
    assert math.isclose(fd, fx, rel_tol=1e-14)
    assert math.isclose(ax, 1.0 + fx, rel_tol=1e-14)
    assert math.isclose(ay, 2.0 + fy, rel_tol=1e-14)
