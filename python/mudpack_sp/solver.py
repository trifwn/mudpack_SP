"""
High-level Python API for the MUDPACK SP 3D separable elliptic PDE solver.
"""

import ctypes
import math
from typing import Callable, Optional, Tuple

import numpy as np

from mudpack_sp._bindings import get_library, wrap_coef_func, wrap_bndyc_func


class Mud3spError(Exception):
    """Exception raised for MUDPACK SP solver errors."""

    ERROR_MESSAGES = {
        -5: "kcycle > 2 or iprer/ipost > 2; may cause excessive computation",
        -4: "PDE has dominant first-order terms (hyperbolic at finest grid); "
            "convergence may fail, try increasing resolution",
        -3: "Singular PDE (all periodic/derivative BCs with cex=cey=cez=0); "
            "convergence may not occur",
        -2: "PDE is not elliptic (cxx*cyy <= 0 at some point)",
        -1: "Did not converge within maxcy cycles; last iterate returned",
        1: "Invalid intl parameter",
        2: "Invalid boundary condition flags",
        3: "Grid coarse-level parameters (ixp, jyq, kzr) must be >= 2",
        4: "Grid exponents (iex, jey, kez) must be >= 1 and <= 50",
        5: "Grid sizes inconsistent: nx != ixp*2^(iex-1)+1 (or ny, nz)",
        6: "iguess must be 0 or 1",
        7: "maxcy must be >= 1",
        8: "method must be 0",
        9: "Work array too small",
        10: "Domain bounds invalid (xa >= xb or yc >= yd or ze >= zf)",
        11: "tolmax must be >= 0",
        12: "Invalid multigrid options",
    }

    def __init__(self, ierror):
        self.ierror = ierror
        msg = self.ERROR_MESSAGES.get(ierror, f"Unknown error code: {ierror}")
        super().__init__(f"mud3sp error {ierror}: {msg}")


# Boundary condition types
BC_PERIODIC = 0
BC_DIRICHLET = 1
BC_MIXED = 2


def _decompose_grid_size(n):
    """Decompose grid size n into (p, e) where n = p * 2^(e-1) + 1.

    Tries to minimize p (the coarse grid parameter) for better multigrid performance.

    Returns:
        (p, e) tuple where p >= 2 and e >= 1

    Raises:
        ValueError: if n cannot be decomposed into valid parameters.
    """
    if n < 3:
        raise ValueError(f"Grid size {n} too small (minimum 3)")

    m = n - 1  # m = p * 2^(e-1)

    # Factor out powers of 2 from m
    e = 1
    temp = m
    while temp % 2 == 0:
        temp //= 2
        e += 1

    p = temp
    if p < 2:
        # p=1 is not allowed; give back one factor of 2
        if e > 1:
            p = 2
            e -= 1
        else:
            raise ValueError(f"Grid size {n} cannot be decomposed (n-1={m} has no valid factoring)")

    if e > 50:
        raise ValueError(f"Grid exponent {e} exceeds maximum of 50")

    # Verify
    assert p * 2**(e-1) + 1 == n, f"Decomposition failed: {p}*2^{e-1}+1 = {p * 2**(e-1) + 1} != {n}"
    return p, e


def solve_3d_separable(
    rhs: np.ndarray,
    domain: Tuple[float, float, float, float, float, float],
    cofx: Callable[[float], Tuple[float, float, float]],
    cofy: Callable[[float], Tuple[float, float, float]],
    cofz: Callable[[float], Tuple[float, float, float]],
    boundary_conditions: Tuple[int, int, int, int, int, int] = (1, 1, 1, 1, 1, 1),
    bndyc: Optional[Callable[[int, float, float], Tuple[float, float]]] = None,
    phi: Optional[np.ndarray] = None,
    tolmax: float = 0.0,
    maxcy: int = 10,
    mgopt: Optional[Tuple[int, int, int, int]] = None,
) -> np.ndarray:
    """Solve a 3D separable elliptic PDE using multigrid.

    Solves:
        cxx(x)*pxx + cx(x)*px + cex(x)*p +
        cyy(y)*pyy + cy(y)*py + cey(y)*p +
        czz(z)*pzz + cz(z)*pz + cez(z)*p = rhs(x,y,z)

    Parameters
    ----------
    rhs : np.ndarray, shape (nx, ny, nz)
        Right-hand side values on the grid. Grid sizes must satisfy:
        n = p * 2^(e-1) + 1 for integers p >= 2 and e >= 1.
    domain : tuple of 6 floats
        (xa, xb, yc, yd, ze, zf) - domain boundaries.
    cofx : callable
        Coefficient function for x: cofx(x) -> (cxx, cx, cex).
    cofy : callable
        Coefficient function for y: cofy(y) -> (cyy, cy, cey).
    cofz : callable
        Coefficient function for z: cofz(z) -> (czz, cz, cez).
    boundary_conditions : tuple of 6 ints, optional
        (nxa, nxb, nyc, nyd, nze, nzf). Each is 0=periodic, 1=Dirichlet, 2=mixed.
        Default is all Dirichlet.
    bndyc : callable, optional
        Boundary condition function: bndyc(kbdy, xory, yorz) -> (alfa, gbdy).
        Required if any boundary uses mixed (type 2) conditions.
    phi : np.ndarray, shape (nx, ny, nz), optional
        Initial guess or boundary values. For Dirichlet boundaries, the
        boundary values must be set in phi. If None, initialized to zeros.
    tolmax : float, optional
        Convergence tolerance. If 0.0 (default), runs exactly maxcy cycles.
    maxcy : int, optional
        Maximum number of multigrid cycles. Default 10.
    mgopt : tuple of 4 ints, optional
        (kcycle, iprer, ipost, intpol). Default (0,0,0,0) uses library defaults:
        W(2,1) cycles with cubic interpolation.

    Returns
    -------
    np.ndarray, shape (nx, ny, nz)
        The computed solution.

    Raises
    ------
    Mud3spError
        If the solver returns a fatal error (ierror > 0).
    ValueError
        If grid sizes are incompatible or inputs are invalid.
    """
    lib = get_library()

    # Validate and prepare rhs
    rhs = np.asarray(rhs, dtype=np.float64, order='F')
    if rhs.ndim != 3:
        raise ValueError(f"rhs must be 3D, got {rhs.ndim}D")

    nx, ny, nz = rhs.shape

    # Decompose grid sizes
    ixp, iex = _decompose_grid_size(nx)
    jyq, jey = _decompose_grid_size(ny)
    kzr, kez = _decompose_grid_size(nz)

    xa, xb, yc, yd, ze, zf = domain
    nxa, nxb, nyc, nyd, nze, nzf = boundary_conditions

    # Prepare phi (solution array)
    if phi is not None:
        phi_arr = np.array(phi, dtype=np.float64, order='F')
        if phi_arr.shape != (nx, ny, nz):
            raise ValueError(f"phi shape {phi_arr.shape} doesn't match rhs shape {rhs.shape}")
    else:
        phi_arr = np.zeros((nx, ny, nz), dtype=np.float64, order='F')

    # Default boundary condition function
    if bndyc is None:
        def bndyc(kbdy, xory, yorz):
            return (0.0, 0.0)

    # Wrap callbacks (keep references alive)
    cfx_cb = wrap_coef_func(cofx)
    cfy_cb = wrap_coef_func(cofy)
    cfz_cb = wrap_coef_func(cofz)
    bndyc_cb = wrap_bndyc_func(bndyc)

    # Set up iparm
    iparm = (ctypes.c_int * 22)()
    iparm[0] = 0           # intl: initialization
    iparm[1] = nxa
    iparm[2] = nxb
    iparm[3] = nyc
    iparm[4] = nyd
    iparm[5] = nze
    iparm[6] = nzf
    iparm[7] = ixp
    iparm[8] = jyq
    iparm[9] = kzr
    iparm[10] = iex
    iparm[11] = jey
    iparm[12] = kez
    iparm[13] = nx
    iparm[14] = ny
    iparm[15] = nz
    iparm[16] = 0          # iguess: no initial guess (FMG)
    iparm[17] = maxcy
    iparm[18] = 0          # method: Gauss-Seidel
    iparm[19] = 0          # length: query

    # Set up fparm
    fparm = (ctypes.c_double * 8)()
    fparm[0] = xa
    fparm[1] = xb
    fparm[2] = yc
    fparm[3] = yd
    fparm[4] = ze
    fparm[5] = zf
    fparm[6] = tolmax

    # Multigrid options
    if mgopt is None:
        mgopt_arr = (ctypes.c_int * 4)(0, 0, 0, 0)
    else:
        mgopt_arr = (ctypes.c_int * 4)(*mgopt)

    # Step 1: Query workspace size
    work_length = ctypes.c_int(0)
    ierror = ctypes.c_int(0)

    lib.mud3sp_get_work_size(
        iparm, fparm, cfx_cb, cfy_cb, cfz_cb, bndyc_cb,
        mgopt_arr, ctypes.byref(work_length), ctypes.byref(ierror)
    )

    if ierror.value > 0 and ierror.value != 9:
        raise Mud3spError(ierror.value)

    # Allocate work array
    wlen = work_length.value
    work = np.zeros(wlen, dtype=np.float64)

    # Step 2: Discretization call (intl=0)
    iparm[0] = 0
    iparm[19] = wlen
    ierror = ctypes.c_int(0)

    # Flatten arrays in Fortran order for the C API
    rhs_flat = np.asfortranarray(rhs).ravel(order='F')
    phi_flat = np.asfortranarray(phi_arr).ravel(order='F')

    lib.mud3sp_c(
        iparm, fparm,
        work.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        cfx_cb, cfy_cb, cfz_cb, bndyc_cb,
        rhs_flat.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        phi_flat.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        mgopt_arr, ctypes.byref(ierror)
    )

    if ierror.value > 0:
        raise Mud3spError(ierror.value)

    # Step 3: Solve call (intl=1)
    iparm[0] = 1
    ierror = ctypes.c_int(0)

    lib.mud3sp_c(
        iparm, fparm,
        work.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        cfx_cb, cfy_cb, cfz_cb, bndyc_cb,
        rhs_flat.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        phi_flat.ctypes.data_as(ctypes.POINTER(ctypes.c_double)),
        mgopt_arr, ctypes.byref(ierror)
    )

    if ierror.value > 0:
        raise Mud3spError(ierror.value)
    elif ierror.value == -1:
        import warnings
        warnings.warn(
            "mud3sp did not converge within maxcy cycles; returning last iterate",
            RuntimeWarning,
        )

    # Reshape back to 3D (Fortran order)
    result = phi_flat.reshape((nx, ny, nz), order='F')
    return result
