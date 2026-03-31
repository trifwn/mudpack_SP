"""
MUDPACK SP - Multigrid solver for 3D separable elliptic PDEs.

A Python interface to the MUDPACK SP Fortran library for solving
separable, constant-coefficient elliptic partial differential equations
on rectangular grids using multigrid methods.
"""

from mudpack_sp.solver import solve_3d_separable, Mud3spError

__version__ = "1.0.0"
__all__ = ["solve_3d_separable", "Mud3spError"]
