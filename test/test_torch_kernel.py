"""Run emitted PyTorch kernels and gradients against direct formulas.

usage: test_torch_kernel.py FORTGEN_CODEGEN TEST_DIR
"""
import math
import os
import subprocess
import sys

try:
    import torch
except ModuleNotFoundError:
    print("torch is not installed; PyTorch values are not checked")
    sys.exit(77)

# The default device of the run: CUDA where present, as for the Warp tests.
DEVICE = "cuda" if torch.cuda.is_available() else "cpu"


def load(codegen, backend, fixtures, name, edit=None):
    source = subprocess.run([codegen, backend, *fixtures], check=True,
                            capture_output=True, text=True).stdout
    if edit is not None:
        source = edit(source)
    namespace = {}
    exec(compile(source, name + ".py", "exec"), namespace)
    return namespace[name]


def close(got, want, rtol=32*2.0**-52):
    return abs(float(got) - want) <= rtol*max(1.0, abs(want))


def behavior(codegen, test_dir):
    kernel = load(codegen, "torch", [os.path.join(test_dir, "behavior_kernel.fgir")],
                  "behavior_kernel")
    x = torch.arange(-32, 33, dtype=torch.float64, device=DEVICE)/8.0
    y = (17 - torch.arange(-32, 33, dtype=torch.float64, device=DEVICE))/16.0
    f, g = kernel(x, y)
    assert f.dtype == torch.float64 and g.dtype == torch.float64, (f.dtype, g.dtype)
    for i in range(x.numel()):
        xi, yi = float(x[i]), float(y[i])
        assert close(f[i], math.sin(xi*yi)/(1.0 + xi*xi)), (i, f[i])
        assert close(g[i], max(0.0, xi) + min(yi, -1.0) + xi**3), (i, g[i])
    f32, g32 = kernel(x.float(), y.float())
    assert f32.dtype == torch.float32 and g32.dtype == torch.float32


def warp_kernel(codegen, test_dir):
    # atan2, an n-ary Max and pi, as in test_warp_kernel.py.
    kernel = load(codegen, "torch", [os.path.join(test_dir, "warp_kernel.fgir")],
                  "warp_kernel")
    rows = [(0.75, -1.25, 0.375, 0.5, 1.5), (-0.5, 2.0, 1.25, 0.125, 2.75)]
    columns = [torch.tensor(c, dtype=torch.float64, device=DEVICE) for c in zip(*rows)]
    got = kernel(*columns)
    for i, (k, n, iota, sigma, z) in enumerate(rows):
        x = k*iota + n
        want = (0.3*x/(x**2 + sigma**2),
                (2 - z)**5*math.exp(-z) + math.pi*math.atan2(z, k) + max(z, k, n),
                x**-2.0, z**0.3 + z**7)
        for j in range(4):
            assert close(got[j][i], want[j]), (i, j, got[j][i], want[j])


def gradient(codegen, test_dir):
    """torch.autograd through the emitted backward against hand derivatives."""
    fixtures = [os.path.join(test_dir, "warp_grad.fgir"),
                os.path.join(test_dir, "warp_grad_vjp.fgir")]
    kernel = load(codegen, "torch-grad", fixtures, "warp_grad")
    xv = [-1.25, -0.5, 0.75, 1.5]
    yv = [0.5, -1.5, 0.25, 2.0]
    x = torch.tensor(xv, dtype=torch.float64, device=DEVICE, requires_grad=True)
    y = torch.tensor(yv, dtype=torch.float64, device=DEVICE, requires_grad=True)
    g, h = kernel(x, y)
    (g + 2.0*h).sum().backward()
    for i in range(4):
        xi, yi = xv[i], yv[i]
        q, r = 1.0 + xi*xi, xi*xi + yi*yi
        dx = yi*math.cos(xi*yi)/q - 2*xi*math.sin(xi*yi)/q**2 + \
            2*(3*xi*xi*math.exp(-yi) - yi/r)
        dy = xi*math.cos(xi*yi)/q + 2*(-xi**3*math.exp(-yi) + xi/r)
        assert close(x.grad[i], dx), (i, x.grad[i], dx)
        assert close(y.grad[i], dy), (i, y.grad[i], dy)
    assert torch.autograd.gradcheck(kernel, (x.detach().requires_grad_(),
                                             y.detach().requires_grad_()))

    # A scalar y broadcast against a vector x gets the summed cotangent.
    ys = torch.tensor(0.5, dtype=torch.float64, device=DEVICE, requires_grad=True)
    xs = x.detach().requires_grad_()
    g, h = kernel(xs, ys)
    (g + 2.0*h).sum().backward()
    want = sum(xi*math.cos(xi*0.5)/(1 + xi*xi) +
               2*(-xi**3*math.exp(-0.5) + xi/(xi*xi + 0.25)) for xi in xv)
    assert ys.grad.shape == () and close(ys.grad, want), (ys.grad, want)

    # Shifting the emitted adjoint of x must shift the gradient, else autograd
    # differentiated the forward itself and ignored the emitted backward.
    shifted = load(codegen, "torch-grad", fixtures, "warp_grad",
                   lambda text: text.replace("return (_sum_to(adjoint[0], x)",
                                             "return (_sum_to(adjoint[0] + 1000.0, x)"))
    x2 = x.detach().requires_grad_()
    y2 = y.detach().requires_grad_()
    g, h = shifted(x2, y2)
    (g + 2.0*h).sum().backward()
    assert torch.equal(x2.grad, x.grad + 1000.0), (x2.grad, x.grad)
    assert torch.equal(y2.grad, y.grad), (y2.grad, y.grad)


def main():
    codegen, test_dir = sys.argv[1:3]
    behavior(codegen, test_dir)
    warp_kernel(codegen, test_dir)
    gradient(codegen, test_dir)
    print("test_torch_kernel: all checks passed with torch", torch.__version__, "on", DEVICE)


if __name__ == "__main__":
    main()
