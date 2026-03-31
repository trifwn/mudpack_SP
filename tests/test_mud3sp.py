"""
Tests for the MUDPACK SP Python API.

Solves the 3D Poisson equation on the unit cube with known analytic solution.
"""

import math
import numpy as np
import pytest

from mudpack_sp import solve_3d_separable, Mud3spError


PI = math.pi


def cofx(x):
    """Coefficient function for x: pxx term only (Laplacian)."""
    return (1.0, 0.0, 0.0)  # cxx=1, cx=0, cex=0


def cofy(y):
    """Coefficient function for y: pyy term only (Laplacian)."""
    return (1.0, 0.0, 0.0)


def cofz(z):
    """Coefficient function for z: pzz term only (Laplacian)."""
    return (1.0, 0.0, 0.0)


def exact_solution(x, y, z):
    """Known analytic solution: sin(pi*x)*sin(pi*y)*sin(pi*z)."""
    return np.sin(PI * x) * np.sin(PI * y) * np.sin(PI * z)


def rhs_function(x, y, z):
    """RHS for the Poisson equation with the given analytic solution."""
    return -3.0 * PI**2 * np.sin(PI * x) * np.sin(PI * y) * np.sin(PI * z)


class TestSolve3dPoisson:
    """Test solving the 3D Poisson equation on the unit cube."""

    def _build_problem(self, nx, ny, nz):
        """Build the RHS and boundary-value arrays for the test problem."""
        xa, xb = 0.0, 1.0
        yc, yd = 0.0, 1.0
        ze, zf = 0.0, 1.0

        x = np.linspace(xa, xb, nx)
        y = np.linspace(yc, yd, ny)
        z = np.linspace(ze, zf, nz)
        X, Y, Z = np.meshgrid(x, y, z, indexing='ij')

        rhs = rhs_function(X, Y, Z)
        phi = np.zeros((nx, ny, nz))

        # Set Dirichlet boundary values
        phi[0, :, :] = exact_solution(xa, Y[0, :, :], Z[0, :, :])
        phi[-1, :, :] = exact_solution(xb, Y[-1, :, :], Z[-1, :, :])
        phi[:, 0, :] = exact_solution(X[:, 0, :], yc, Z[:, 0, :])
        phi[:, -1, :] = exact_solution(X[:, -1, :], yd, Z[:, -1, :])
        phi[:, :, 0] = exact_solution(X[:, :, 0], Y[:, :, 0], ze)
        phi[:, :, -1] = exact_solution(X[:, :, -1], Y[:, :, -1], zf)

        return rhs, phi, X, Y, Z

    def test_poisson_33x33x33(self):
        """Test Poisson solve on 33x33x33 grid (nx = 2*2^4+1)."""
        nx = ny = nz = 33
        rhs, phi, X, Y, Z = self._build_problem(nx, ny, nz)

        result = solve_3d_separable(
            rhs=rhs,
            domain=(0.0, 1.0, 0.0, 1.0, 0.0, 1.0),
            cofx=cofx,
            cofy=cofy,
            cofz=cofz,
            boundary_conditions=(1, 1, 1, 1, 1, 1),
            phi=phi,
        )

        expected = exact_solution(X, Y, Z)
        max_error = np.max(np.abs(result - expected))
        print(f"33x33x33 max error: {max_error:.6e}")
        assert max_error < 1e-3, f"Max error {max_error} exceeds tolerance"

    def test_poisson_17x17x17(self):
        """Test Poisson solve on smaller 17x17x17 grid (nx = 2*2^3+1)."""
        nx = ny = nz = 17
        rhs, phi, X, Y, Z = self._build_problem(nx, ny, nz)

        result = solve_3d_separable(
            rhs=rhs,
            domain=(0.0, 1.0, 0.0, 1.0, 0.0, 1.0),
            cofx=cofx,
            cofy=cofy,
            cofz=cofz,
            boundary_conditions=(1, 1, 1, 1, 1, 1),
            phi=phi,
        )

        expected = exact_solution(X, Y, Z)
        max_error = np.max(np.abs(result - expected))
        print(f"17x17x17 max error: {max_error:.6e}")
        # Coarser grid, larger error acceptable
        assert max_error < 5e-3, f"Max error {max_error} exceeds tolerance"

    def test_convergence_order(self):
        """Test that error decreases with grid refinement (2nd order)."""
        errors = []
        grid_sizes = [9, 17, 33]

        for n in grid_sizes:
            rhs, phi, X, Y, Z = self._build_problem(n, n, n)
            result = solve_3d_separable(
                rhs=rhs,
                domain=(0.0, 1.0, 0.0, 1.0, 0.0, 1.0),
                cofx=cofx,
                cofy=cofy,
                cofz=cofz,
                boundary_conditions=(1, 1, 1, 1, 1, 1),
                phi=phi,
            )
            expected = exact_solution(X, Y, Z)
            errors.append(np.max(np.abs(result - expected)))

        # Errors should decrease. For 2nd order, doubling resolution
        # should roughly quarter the error (ratio ~ 4).
        for i in range(1, len(errors)):
            assert errors[i] < errors[i-1], (
                f"Error did not decrease: grid {grid_sizes[i]} error "
                f"({errors[i]:.6e}) >= grid {grid_sizes[i-1]} error ({errors[i-1]:.6e})"
            )


class TestGridDecomposition:
    """Test grid size decomposition utility."""

    def test_valid_sizes(self):
        from mudpack_sp.solver import _decompose_grid_size
        # nx = p * 2^(e-1) + 1
        # 33 = 2 * 16 + 1 -> p=2, e=5
        p, e = _decompose_grid_size(33)
        assert p * 2**(e-1) + 1 == 33
        assert p >= 2

        # 17 = 2 * 8 + 1 -> p=2, e=4
        p, e = _decompose_grid_size(17)
        assert p * 2**(e-1) + 1 == 17
        assert p >= 2

    def test_invalid_size(self):
        from mudpack_sp.solver import _decompose_grid_size
        with pytest.raises(ValueError):
            _decompose_grid_size(2)  # Too small


class TestErrorHandling:
    """Test error reporting."""

    def test_invalid_domain(self):
        """xa >= xb should raise an error."""
        rhs = np.zeros((5, 5, 5))
        with pytest.raises((Mud3spError, ValueError)):
            solve_3d_separable(
                rhs=rhs,
                domain=(1.0, 0.0, 0.0, 1.0, 0.0, 1.0),  # xa > xb
                cofx=cofx,
                cofy=cofy,
                cofz=cofz,
            )
