"""Execute emitted JAX kernels under jit and vmap against direct formulas.

usage: test_jax_kernel.py FORTGEN_CODEGEN TEST_DIR
"""
import cmath
import math
import os
import subprocess
import sys

try:
    import jax
    import jax.numpy as jnp
except ModuleNotFoundError:
    print("jax is not installed; JAX values are not checked")
    sys.exit(77)


def load(codegen, fixture, name):
    source = subprocess.run([codegen, "jax", fixture], check=True,
                            capture_output=True, text=True).stdout
    namespace = {}
    exec(compile(source, name + ".py", "exec"), namespace)
    return namespace[name]


def close(got, want, rtol=32*2.0**-52):
    return abs(complex(got) - complex(want)) <= rtol*max(1.0, abs(want))


def behavior(codegen, fixture):
    # Same samples and formulas as the compiled real128 oracle.
    kernel = jax.jit(jax.vmap(load(codegen, fixture, "behavior_kernel")))
    x = jnp.arange(-32, 33)/8.0
    y = (17 - jnp.arange(-32, 33))/16.0
    f, g = kernel(x, y)
    assert f.dtype == jnp.float64 and g.dtype == jnp.float64, (f.dtype, g.dtype)
    for i in range(x.size):
        xi, yi = float(x[i]), float(y[i])
        assert close(f[i], math.sin(xi*yi)/(1.0 + xi*xi)), (i, f[i])
        assert close(g[i], max(0.0, xi) + min(yi, -1.0) + xi**3), (i, g[i])
    # Reverse mode through the emitted temporaries.
    df = jax.grad(lambda a, b: load(codegen, fixture, "behavior_kernel")(a, b)[0])
    xi, yi = 0.75, -0.5
    want = yi*math.cos(xi*yi)/(1 + xi*xi) - 2*xi*math.sin(xi*yi)/(1 + xi*xi)**2
    assert close(df(xi, yi), want), (df(xi, yi), want)


def python_kernel(codegen, fixture):
    kernel = jax.jit(load(codegen, fixture, "python_kernel"))
    k, n, iota, sigma, z = 0.75, -1.25, 0.375, 0.5, 1.5
    x = k*iota + n
    want = (1j*x/(x**2 + sigma**2),
            (2 - z)**5*math.exp(-z) + math.pi*math.atan2(z, k) + max(z, k, n),
            x**-2.0, math.sqrt(z) + z**7)
    got = kernel(k, n, iota, sigma, z)
    assert got[0].dtype == jnp.complex128, got[0].dtype
    for value, expected in zip(got, want):
        assert close(value, expected), (value, expected)


def select_kernel(codegen, fixture):
    kernel = jax.jit(jax.vmap(load(codegen, fixture, "select_kernel")))
    x = jnp.arange(-8, 9)/4.0
    y = (6 - jnp.arange(-8, 9))/8.0
    got = kernel(x, y)
    for i in range(x.size):
        xi, yi = float(x[i]), float(y[i])
        f = math.sin(xi)/xi if xi != 0.0 else 1.0
        g = xi*yi if xi < yi else xi + yi
        h = (xi*yi if xi <= yi else xi + yi) + min(xi, yi, 0.25)
        if xi == yi:
            h += max(xi, yi, 0.25)
        for j, want in enumerate((f, g, h)):
            assert close(got[j][i], want), (i, j, got[j][i], want)


def batch_kernel(codegen, fixture):
    source = subprocess.run([codegen, "jax-batch", fixture], check=True,
                            capture_output=True, text=True).stdout
    namespace = {}
    exec(compile(source, "batch_kernel.py", "exec"), namespace)
    kernel = jax.jit(namespace["batch_kernel_batch"])
    n = 65
    x = (jnp.arange(1, n + 1) - 33)/8.0
    y = (50 - jnp.arange(1, n + 1))/16.0
    a = 0.625
    fg, hv = kernel(jnp.stack([y, x], axis=1), a)
    assert fg.shape == (n, 2) and hv.shape == (n,), (fg.shape, hv.shape)
    for i in range(n):
        xi, yi = float(x[i]), float(y[i])
        assert close(fg[i, 1], math.sin(xi*yi)/(1.0 + xi*xi)), i
        assert close(fg[i, 0], max(0.0, xi) + min(yi, -1.0) + xi**3 + a), i
        assert close(hv[i], a*xi*math.exp(yi)), i


def main():
    codegen, test_dir = sys.argv[1:3]
    behavior(codegen, os.path.join(test_dir, "behavior_kernel.fgir"))
    python_kernel(codegen, os.path.join(test_dir, "python_kernel.fgir"))
    select_kernel(codegen, os.path.join(test_dir, "select_kernel.fgir"))
    batch_kernel(codegen, os.path.join(test_dir, "batch_kernel.fgir"))
    print("test_jax_kernel: all checks passed with jax", jax.__version__)


if __name__ == "__main__":
    main()
