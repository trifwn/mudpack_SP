## Modern Fortran Refactoring of MUDPACK SP Package (SPAG v8, F90)

This repository provides a **clean Fortran 90** refactoring of the **SP (Separable) package** from the original **MUDPACK** library, developed by the National Center for Atmospheric Research (NCAR). The goal is to preserve the numerical behavior of the SP routines while modernizing code structure, improving readability, and ensuring compatibility with contemporary Fortran compilers.

### About MUDPACK SP

* **MUDPACK** is a collection of Fortran subroutines for solving elliptic partial differential equations using multigrid techniques on rectangular grids.
* The **SP package** targets separable, constant-coefficient elliptic problems in 1D, 2D, and 3D Cartesian domains with homogeneous boundary conditions.

### Refactoring Highlights

* Fully converted to Fortran 90 with `MODULE`s and explicit interfaces
* Modern naming conventions and consistent formatting
* Modular code layout for easier maintenance and extension
* No changes to underlying algorithms; numerical results are identical to the original
* **C API wrapper** via `iso_c_binding` for cross-language interoperability
* **Python package** (`mudpack-sp`) with high-level API

### Repository Contents

```
src/            # Fortran 90 source files for SP routines
tests/          # Fortran and Python test programs
python/         # Python package (mudpack_sp)
cmake/          # CMake config files
pyproject.toml  # Python packaging configuration
README.md       # This file
```

### Prerequisites

* A Fortran 90–compatible compiler (e.g., gfortran, ifort)
* CMake 3.15+
* Python 3.9+ with NumPy (for Python API)

### Building (Fortran)

```bash
mkdir -p build && cd build
cmake ..
make
```

### Testing (Fortran)

```bash
cd build
ctest --output-on-failure
```

### Python Installation

Install directly from source (requires a Fortran compiler):

```bash
pip install .
```

### Python Usage

```python
import numpy as np
from mudpack_sp import solve_3d_separable

# Solve the 3D Poisson equation: pxx + pyy + pzz = rhs
# on the unit cube [0,1]^3 with Dirichlet boundary conditions

# Coefficient functions (Laplacian: cxx=cyy=czz=1, no first-order terms)
def cofx(x): return (1.0, 0.0, 0.0)  # (cxx, cx, cex)
def cofy(y): return (1.0, 0.0, 0.0)  # (cyy, cy, cey)
def cofz(z): return (1.0, 0.0, 0.0)  # (czz, cz, cez)

# Grid: 33x33x33 (must satisfy n = p * 2^(e-1) + 1)
nx = ny = nz = 33
x = np.linspace(0, 1, nx)
y = np.linspace(0, 1, ny)
z = np.linspace(0, 1, nz)
X, Y, Z = np.meshgrid(x, y, z, indexing='ij')

# Right-hand side and boundary values
rhs = -3 * np.pi**2 * np.sin(np.pi*X) * np.sin(np.pi*Y) * np.sin(np.pi*Z)
phi = np.zeros((nx, ny, nz))  # Set Dirichlet BCs on boundaries

solution = solve_3d_separable(
    rhs=rhs,
    domain=(0.0, 1.0, 0.0, 1.0, 0.0, 1.0),
    cofx=cofx, cofy=cofy, cofz=cofz,
    boundary_conditions=(1, 1, 1, 1, 1, 1),  # Dirichlet on all faces
    phi=phi,
)
```

### Python Testing

```bash
pip install pytest
pytest tests/test_mud3sp.py -v
```

### Publishing to PyPI

The package uses `scikit-build-core` for building Fortran extensions:

```bash
pip install build
python -m build
twine upload dist/*
```

For binary wheels, use [cibuildwheel](https://cibuildwheel.readthedocs.io/) in CI/CD.

## Importing MUDPACK into Your Fortran/CMake Project

### Using FetchContent (CMake 3.11+)

```cmake
cmake_minimum_required(VERSION 3.11)
project(YourProject)

include(FetchContent)

FetchContent_Declare(mudpack_sp
    GIT_REPOSITORY https://github.com/trifwn/mudpack_sp
    GIT_TAG main
    TLS_VERIFY true
)

FetchContent_MakeAvailable(mudpack_sp)

add_executable(your_program main.f90)
target_link_libraries(your_program PRIVATE mudpack_sp)
```

### Using find_package (for installed MUDPACK)

```cmake
cmake_minimum_required(VERSION 3.10)
project(YourProject)

find_package(mudpack_sp REQUIRED)

add_executable(your_program main.f90)
target_link_libraries(your_program PRIVATE mudpack::mudpack_sp)
```

### Requirements
- CMake 3.15+ (for FetchContent: 3.11+)
- A Fortran compiler (gfortran, ifort, or ifx)

### License

This refactored code is released under the [MIT License](LICENSE).
