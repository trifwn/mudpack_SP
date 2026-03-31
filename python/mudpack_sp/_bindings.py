"""
Low-level ctypes bindings to the MUDPACK SP Fortran shared library.
"""

import ctypes
import ctypes.util
import os
import sys
from pathlib import Path

import numpy as np


# Callback function types (matching the C API signatures)
# cfx/cfy/cfz: void func(double x, double *cxx, double *cx, double *cex)
COEF_FUNC = ctypes.CFUNCTYPE(
    None,
    ctypes.c_double,                           # x (passed by value)
    ctypes.POINTER(ctypes.c_double),           # cxx
    ctypes.POINTER(ctypes.c_double),           # cx
    ctypes.POINTER(ctypes.c_double),           # cex
)

# bndyc: void func(int kbdy, double xory, double yorz, double *alfa, double *gbdy)
BNDYC_FUNC = ctypes.CFUNCTYPE(
    None,
    ctypes.c_int,                              # kbdy (passed by value)
    ctypes.c_double,                           # xory (passed by value)
    ctypes.c_double,                           # yorz (passed by value)
    ctypes.POINTER(ctypes.c_double),           # alfa
    ctypes.POINTER(ctypes.c_double),           # gbdy
)


def _find_library():
    """Find the mudpack_sp shared library."""
    # Check alongside the Python package (installed via scikit-build-core)
    pkg_dir = Path(__file__).parent
    candidates = [
        pkg_dir / "libmudpack_sp.so",
        pkg_dir / "mudpack_sp.so",
        pkg_dir / "libmudpack_sp.dylib",
        pkg_dir / "mudpack_sp.dylib",
    ]

    # Check in common library paths relative to the package
    for parent in [pkg_dir.parent, pkg_dir.parent / "lib", pkg_dir.parent.parent / "lib"]:
        candidates.append(parent / "libmudpack_sp.so")
        candidates.append(parent / "libmudpack_sp.dylib")

    # Check build directory (for development)
    repo_root = pkg_dir.parent.parent
    for build_dir in ["build", "builddir", "_skbuild"]:
        candidates.append(repo_root / build_dir / "libmudpack_sp.so")
        candidates.append(repo_root / build_dir / "libmudpack_sp.dylib")

    for path in candidates:
        if path.exists():
            return str(path)

    # Try system library path
    lib = ctypes.util.find_library("mudpack_sp")
    if lib:
        return lib

    raise OSError(
        "Could not find libmudpack_sp shared library. "
        "Ensure the package is properly installed or set LD_LIBRARY_PATH."
    )


def _load_library():
    """Load the mudpack_sp shared library."""
    lib_path = _find_library()
    lib = ctypes.CDLL(lib_path)

    # Set up mud3sp_c signature
    lib.mud3sp_c.restype = None
    lib.mud3sp_c.argtypes = [
        ctypes.POINTER(ctypes.c_int),       # iparm(22)
        ctypes.POINTER(ctypes.c_double),     # fparm(8)
        ctypes.POINTER(ctypes.c_double),     # work(*)
        COEF_FUNC,                           # cfx
        COEF_FUNC,                           # cfy
        COEF_FUNC,                           # cfz
        BNDYC_FUNC,                          # bndyc
        ctypes.POINTER(ctypes.c_double),     # rhs(*)
        ctypes.POINTER(ctypes.c_double),     # phi(*)
        ctypes.POINTER(ctypes.c_int),        # mgopt(4)
        ctypes.POINTER(ctypes.c_int),        # ierror
    ]

    # Set up mud3sp_get_work_size signature
    lib.mud3sp_get_work_size.restype = None
    lib.mud3sp_get_work_size.argtypes = [
        ctypes.POINTER(ctypes.c_int),        # iparm(22)
        ctypes.POINTER(ctypes.c_double),     # fparm(8)
        COEF_FUNC,                           # cfx
        COEF_FUNC,                           # cfy
        COEF_FUNC,                           # cfz
        BNDYC_FUNC,                          # bndyc
        ctypes.POINTER(ctypes.c_int),        # mgopt(4)
        ctypes.POINTER(ctypes.c_int),        # work_length
        ctypes.POINTER(ctypes.c_int),        # ierror
    ]

    return lib


# Module-level library instance (lazy loaded)
_lib = None


def get_library():
    """Get or load the shared library (singleton)."""
    global _lib
    if _lib is None:
        _lib = _load_library()
    return _lib


def wrap_coef_func(py_func):
    """Wrap a Python coefficient function into a ctypes callback.

    The Python function should have signature: f(x) -> (cxx, cx, cex)
    """
    @COEF_FUNC
    def wrapper(x, cxx, cx, cex):
        result = py_func(x)
        cxx[0] = result[0]
        cx[0] = result[1]
        cex[0] = result[2]
    return wrapper


def wrap_bndyc_func(py_func):
    """Wrap a Python boundary condition function into a ctypes callback.

    The Python function should have signature: f(kbdy, xory, yorz) -> (alfa, gbdy)
    """
    @BNDYC_FUNC
    def wrapper(kbdy, xory, yorz, alfa, gbdy):
        result = py_func(kbdy, xory, yorz)
        alfa[0] = result[0]
        gbdy[0] = result[1]
    return wrapper
