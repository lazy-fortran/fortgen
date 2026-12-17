"""Launch emitted Warp kernels on the default device against direct formulas.

usage: test_warp_kernel.py FORTGEN_CODEGEN TEST_DIR
"""
import importlib.util
import math
import os
import subprocess
import sys
import tempfile

try:
    import numpy as np
    import warp as wp
except ModuleNotFoundError:
    print("warp is not installed; Warp values are not checked")
    sys.exit(77)

wp.config.quiet = True


def load(codegen, backend, fixture, name, directory, edit=None):
    # Warp reads kernel source with inspect, so the module must be a file.
    fixtures = fixture if isinstance(fixture, list) else [fixture]
    source = subprocess.run([codegen, backend, *fixtures], check=True,
                            capture_output=True, text=True).stdout
    if edit is not None:
        source = edit(source)
    path = os.path.join(directory, name + "_" + backend.replace("-", "_") + ".py")
    with open(path, "w") as handle:
        handle.write(source)
    spec = importlib.util.spec_from_file_location(os.path.basename(path)[:-3], path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(got, want, rtol=32*2.0**-52):
    return abs(got - want) <= rtol*max(1.0, abs(want))


def points(leaf, args, dtype, n_out):
    """Evaluate `leaf` at the columns of `args` in a kernel built here."""
    n = len(args[0])
    inputs = wp.array(np.stack(args, axis=1), dtype=dtype)
    result = wp.zeros((n, n_out), dtype=dtype)
    arity = len(args)

    @wp.kernel(module="unique")
    def run(a: wp.array2d(dtype=dtype), out: wp.array2d(dtype=dtype)):
        i = wp.tid()
        if wp.static(arity == 2):
            values = leaf(a[i, 0], a[i, 1])
        else:
            values = leaf(a[i, 0], a[i, 1], a[i, 2], a[i, 3], a[i, 4])
        for j in range(wp.static(n_out)):
            out[i, j] = values[j]

    wp.launch(run, dim=n, inputs=[inputs], outputs=[result])
    return result.numpy()


def warp_formulas(k, n, iota, sigma, z):
    x = k*iota + n
    return (0.3*x/(x**2 + sigma**2),
            (2 - z)**5*math.exp(-z) + math.pi*math.atan2(z, k) + max(z, k, n),
            x**-2.0, z**0.3 + z**7)


def warp_kernel(codegen, test_dir, directory):
    leaf = load(codegen, "warp", os.path.join(test_dir, "warp_kernel.fgir"),
                "warp_kernel", directory).warp_kernel
    rows = [(0.75, -1.25, 0.375, 0.5, 1.5), (-0.5, 2.0, 1.25, 0.125, 2.75),
            (1.5, 0.25, -0.75, 2.0, 0.0625)]
    got = points(leaf, [np.array(c) for c in zip(*rows)], wp.float64, 4)
    for i, row in enumerate(rows):
        for j, want in enumerate(warp_formulas(*row)):
            assert close(got[i, j], want), (i, j, got[i, j], want)


def behavior(codegen, test_dir, directory):
    leaf = load(codegen, "warp", os.path.join(test_dir, "behavior_kernel.fgir"),
                "behavior_kernel", directory).behavior_kernel
    x = np.arange(-32, 33)/8.0
    y = (17 - np.arange(-32, 33))/16.0
    got = points(leaf, [x, y], wp.float64, 2)
    for i in range(x.size):
        xi, yi = x[i], y[i]
        assert close(got[i, 0], math.sin(xi*yi)/(1.0 + xi*xi)), (i, got[i, 0])
        assert close(got[i, 1], max(0.0, xi) + min(yi, -1.0) + xi**3), (i, got[i, 1])


def select(codegen, test_dir, directory):
    leaf = load(codegen, "warp", os.path.join(test_dir, "select_kernel.fgir"),
                "select_kernel", directory).select_kernel
    x = np.arange(-8, 9)/4.0
    y = (6 - np.arange(-8, 9))/8.0
    got = points(leaf, [x, y], wp.float64, 3)
    for i in range(x.size):
        xi, yi = x[i], y[i]
        f = math.sin(xi)/xi if xi != 0.0 else 1.0
        g = xi*yi if xi < yi else xi + yi
        h = (xi*yi if xi <= yi else xi + yi) + min(xi, yi, 0.25)
        if xi == yi:
            h += max(xi, yi, 0.25)
        for j, want in enumerate((f, g, h)):
            assert close(got[i, j], want), (i, j, got[i, j], want)


def batch(codegen, test_dir, directory):
    module = load(codegen, "warp-batch", os.path.join(test_dir, "batch_kernel.fgir"),
                  "batch_kernel", directory)
    n = 65
    x = (np.arange(1, n + 1) - 33)/8.0
    y = (50 - np.arange(1, n + 1))/16.0
    a = 0.625
    pts = wp.array(np.stack([y, x], axis=1), dtype=wp.float64)
    fg = wp.zeros((n, 2), dtype=wp.float64)
    hv = wp.zeros(n, dtype=wp.float64)
    wp.launch(module.batch_kernel_batch, dim=n, inputs=[pts, fg, hv, a])
    fg, hv = fg.numpy(), hv.numpy()
    for i in range(n):
        xi, yi = x[i], y[i]
        assert close(fg[i, 1], math.sin(xi*yi)/(1.0 + xi*xi)), i
        assert close(fg[i, 0], max(0.0, xi) + min(yi, -1.0) + xi**3 + a), i
        assert close(hv[i], a*xi*math.exp(yi)), i


def tape(codegen, test_dir, directory):
    """Reverse mode of wp.Tape through the emitted leaf against hand derivatives."""
    module = load(codegen, "warp-batch", os.path.join(test_dir, "batch_kernel.fgir"),
                  "batch_kernel", directory)
    x = np.array([-1.25, -0.5, 0.75, 1.5])
    y = np.array([0.5, -1.5, 0.25, 2.0])
    a = 0.625
    pts = wp.array(np.stack([y, x], axis=1), dtype=wp.float64, requires_grad=True)
    fg = wp.zeros((4, 2), dtype=wp.float64, requires_grad=True)
    hv = wp.zeros(4, dtype=wp.float64, requires_grad=True)
    with wp.Tape() as t:
        wp.launch(module.batch_kernel_batch, dim=4, inputs=[pts, fg, hv, a])
    # Seed f + h: d/dx and d/dy of sin(x y)/(1 + x^2) + a x exp(y).
    t.backward(grads={fg: wp.array(np.tile([0.0, 1.0], (4, 1)), dtype=wp.float64),
                      hv: wp.array(np.ones(4), dtype=wp.float64)})
    grad = pts.grad.numpy()
    for i in range(4):
        xi, yi = x[i], y[i]
        q = 1.0 + xi*xi
        dx = yi*math.cos(xi*yi)/q - 2*xi*math.sin(xi*yi)/q**2 + a*math.exp(yi)
        dy = xi*math.cos(xi*yi)/q + a*xi*math.exp(yi)
        assert close(grad[i, 1], dx), (i, grad[i, 1], dx)
        assert close(grad[i, 0], dy), (i, grad[i, 0], dy)


def tape_power(codegen, test_dir, directory):
    """d/dz of (2 - z)**5 through wp.pow, also where the base is negative."""
    leaf = load(codegen, "warp", os.path.join(test_dir, "warp_kernel.fgir"),
                "warp_kernel", directory).warp_kernel
    z = wp.array([0.5, 2.75], dtype=wp.float64, requires_grad=True)
    h = wp.zeros(2, dtype=wp.float64, requires_grad=True)
    k, n = 0.75, -1.25

    @wp.kernel(module="unique")
    def run(z: wp.array(dtype=wp.float64), h: wp.array(dtype=wp.float64)):
        i = wp.tid()
        g, hz, r, s = leaf(wp.float64(0.75), wp.float64(-1.25), wp.float64(0.375),
                      wp.float64(0.5), z[i])
        h[i] = hz

    with wp.Tape() as t:
        wp.launch(run, dim=2, inputs=[z], outputs=[h])
    t.backward(grads={h: wp.array([1.0, 1.0], dtype=wp.float64)})
    for zi, got in zip([0.5, 2.75], z.grad.numpy()):
        want = (-5*(2 - zi)**4 - (2 - zi)**5)*math.exp(-zi) + \
            math.pi*k/(k*k + zi*zi) + (1.0 if zi > max(k, n) else 0.0)
        assert close(got, want), (zi, got, want)


def custom_gradient(codegen, test_dir, directory):
    """wp.Tape through @wp.func_grad from the symbolic reverse derivative."""
    fixtures = [os.path.join(test_dir, "warp_grad.fgir"),
                os.path.join(test_dir, "warp_grad_vjp.fgir")]
    x = np.array([-1.25, -0.5, 0.75, 1.5])
    y = np.array([0.5, -1.5, 0.25, 2.0])

    def tape_gradient(name, edit=None):
        leaf = load(codegen, "warp-grad", fixtures, name, directory, edit).warp_grad

        @wp.kernel(module="unique")
        def run(x: wp.array(dtype=wp.float64), y: wp.array(dtype=wp.float64),
                out: wp.array(dtype=wp.float64)):
            i = wp.tid()
            g, h = leaf(x[i], y[i])
            out[i] = g + wp.float64(2.0)*h

        xs = wp.array(x, dtype=wp.float64, requires_grad=True)
        ys = wp.array(y, dtype=wp.float64, requires_grad=True)
        out = wp.zeros(4, dtype=wp.float64, requires_grad=True)
        with wp.Tape() as t:
            wp.launch(run, dim=4, inputs=[xs, ys], outputs=[out])
        t.backward(grads={out: wp.array(np.ones(4), dtype=wp.float64)})
        return xs.grad.numpy(), ys.grad.numpy()

    gx, gy = tape_gradient("warp_grad")
    for i in range(4):
        xi, yi = x[i], y[i]
        q, r = 1.0 + xi*xi, xi*xi + yi*yi
        dx = yi*math.cos(xi*yi)/q - 2*xi*math.sin(xi*yi)/q**2 + \
            2*(3*xi*xi*math.exp(-yi) - yi/r)
        dy = xi*math.cos(xi*yi)/q + 2*(-xi**3*math.exp(-yi) + xi/r)
        assert close(gx[i], dx), (i, gx[i], dx)
        assert close(gy[i], dy), (i, gy[i], dy)
    # Shifting the emitted adjoint of x must shift the tape gradient, else
    # Warp differentiated the leaf itself and ignored the func_grad.
    gx_shifted, gy_same = tape_gradient("warp_grad_shifted", lambda text: text.replace(
        "wp.adjoint[x] += ", "wp.adjoint[x] += wp.float64(1000.0) + "))
    assert np.array_equal(gx_shifted, gx + 1000.0), (gx_shifted, gx)
    assert np.array_equal(gy_same, gy), (gy_same, gy)


def real32(codegen, test_dir, directory):
    with open(os.path.join(test_dir, "behavior_kernel.fgir")) as handle:
        text = handle.read().replace("precision real64", "precision real32")
    fixture = os.path.join(directory, "behavior32.fgir")
    with open(fixture, "w") as handle:
        handle.write(text.replace("kernel behavior_kernel", "kernel behavior32"))
    leaf = load(codegen, "warp", fixture, "behavior32", directory).behavior32
    x = np.arange(-8, 9)/4.0
    y = (5 - np.arange(-8, 9))/8.0
    got = points(leaf, [x.astype(np.float32), y.astype(np.float32)], wp.float32, 2)
    assert got.dtype == np.float32, got.dtype
    for i in range(x.size):
        xi, yi = x[i], y[i]
        assert close(got[i, 0], math.sin(xi*yi)/(1.0 + xi*xi), 8*2.0**-23), i
        assert close(got[i, 1], max(0.0, xi) + min(yi, -1.0) + xi**3, 8*2.0**-23), i


def main():
    codegen, test_dir = sys.argv[1:3]
    with tempfile.TemporaryDirectory() as directory:
        warp_kernel(codegen, test_dir, directory)
        behavior(codegen, test_dir, directory)
        select(codegen, test_dir, directory)
        batch(codegen, test_dir, directory)
        tape(codegen, test_dir, directory)
        tape_power(codegen, test_dir, directory)
        custom_gradient(codegen, test_dir, directory)
        real32(codegen, test_dir, directory)
    print("test_warp_kernel: all checks passed with warp", wp.__version__,
          "on", wp.get_device())


if __name__ == "__main__":
    main()
