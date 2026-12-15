! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Routines for generating grid points in 1D, 2D and 3D.
!
! Description:
!   This module contains routines for generating a set of points.
!
!   - `ExpMesh` generates the nodes of an exponential mesh in 1D. The
!     size of the elements grows (or shrinks) geometrically.
!   - `Linspace` generates linearly spaced points in 1D.
!   - `Logspace` generates logarithmically spaced points in 1D.
!   - `MeshGrid` generates the coordinates of the points of a 2D or 3D
!     rectangular grid from the grid vectors.
!
!   These routines are available for `REAL64` and `REAL32`.

MODULE GridPointUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE

PRIVATE
PUBLIC :: ExpMesh
PUBLIC :: Linspace
PUBLIC :: Logspace
PUBLIC :: MeshGrid

!----------------------------------------------------------------------------
!                                                            ExpMesh@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Nodes of an exponential mesh in 1D, REAL64 and REAL32.
!
! Returns the `N + 1` nodes of a 1D mesh of `N` elements on the
! interval from `rmin` to `rmax`.
! The element size changes by a constant factor from one element to
! the next.
! The argument `a` is the size of the last element divided by the size
! of the first element.
!
! If `a > 1`, the elements grow from left to right.
! If `0 < a < 1`, the elements shrink from left to right.
! If `a = 1`, the mesh is uniform.
! If `N = 1`, the result is `[rmin, rmax]` for any `a`.
!
! @note
! `N` must be at least 1 and `a` must be positive.
! The function does not check this.
! @endnote
!
! Changes:
!   - 2026-12-12: the nodes are accurate for `a` close to 1
!
! Returns:
!   ans : REAL(REAL64) or REAL(REAL32), shape (N+1) - nodes of the mesh
!
! Formula:
!   For $a \ne 1$ and $N > 1$, let
!
!   $$\beta = \frac{\ln a}{N - 1}, \qquad
!   \alpha = \frac{r_{\max} - r_{\min}}{e^{\beta N} - 1}$$
!
!   Then the nodes are
!
!   $$x_i = r_{\min} + \alpha\left(e^{\beta (i-1)} - 1\right),
!   \qquad i = 1, \ldots, N + 1$$
!
!   The size of the i-th element is
!   $h_i = x_{i+1} - x_i = \alpha\,(e^{\beta} - 1)\,e^{\beta (i-1)}$,
!   so that $h_N / h_1 = a$. For $a = 1$,
!
!   $$x_i = r_{\min} + (i-1)\,\frac{r_{\max} - r_{\min}}{N}$$
!
! Examples
!
! - [test 1](|base|GridPointUtility/examples/ExpMesh_test_1.F90)
!   with growing elements
! - [test 2](|base|GridPointUtility/examples/ExpMesh_test_2.F90)
!   with shrinking elements
! - [test 3](|base|GridPointUtility/examples/ExpMesh_test_3.F90)
!   with `a = 1` and `N = 1`
! - [test 4](|base|GridPointUtility/examples/ExpMesh_test_4.F90)
!   with `a` close to 1 and with a very large `a`
!
! See also: [[Linspace]]

INTERFACE ExpMesh
  MODULE PURE FUNCTION ExpMesh_Real64(rmin, rmax, a, N) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: rmin
    !! left end of the 1D domain
    REAL(REAL64), INTENT(IN) :: rmax
    !! right end of the 1D domain
    REAL(REAL64), INTENT(IN) :: a
    !! size of the last element divided by the size of the first one,
    !! must be positive; `a = 1` gives a uniform mesh
    INTEGER(I4B), INTENT(IN) :: N
    !! number of elements in the mesh, at least 1
    REAL(REAL64) :: ans(N + 1)
    !! nodes of the mesh, size `N + 1`
  END FUNCTION ExpMesh_Real64

  MODULE PURE FUNCTION ExpMesh_Real32(rmin, rmax, a, N) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: rmin
    !! left end of the 1D domain
    REAL(REAL32), INTENT(IN) :: rmax
    !! right end of the 1D domain
    REAL(REAL32), INTENT(IN) :: a
    !! size of the last element divided by the size of the first one,
    !! must be positive; `a = 1` gives a uniform mesh
    INTEGER(I4B), INTENT(IN) :: N
    !! number of elements in the mesh, at least 1
    REAL(REAL32) :: ans(N + 1)
    !! nodes of the mesh, size `N + 1`
  END FUNCTION ExpMesh_Real32
END INTERFACE ExpMesh

!----------------------------------------------------------------------------
!                                                           Linspace@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Linearly spaced vector, REAL64 and REAL32.
!
! Returns `N` points evenly spaced from `a` to `b`.
! The first point is `a` and the last point is `b`.
! The function allocates the result.
!
! Without `N`, the function returns 100 points.
! If `N = 1`, it returns only `a`.
! If `a > b`, the points decrease.
!
! Changes:
!   - 2026-12-12: the last point is exactly `b`
!
! Returns:
!   ans : REAL(REAL64) or REAL(REAL32), ALLOCATABLE, shape (N) - points
!
! Formula:
!   $$x_i = a + (i - 1)\,\frac{b - a}{N - 1}, \qquad i = 1, \ldots, N$$
!
! Examples
!
! - [test 1](|base|GridPointUtility/examples/Linspace_test_1.F90)
! - [test 2](|base|GridPointUtility/examples/Linspace_test_2.F90)
!   with the default `N`, `N = 1`, `N = 2` and decreasing points
! - [test 3](|base|GridPointUtility/examples/Linspace_test_3.F90)
!   last point
!
! See also: [[Logspace]]

INTERFACE LinSpace
  MODULE PURE FUNCTION Linspace_Real64(a, b, N) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: a
    !! first point
    REAL(REAL64), INTENT(IN) :: b
    !! last point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
    !! number of points including `a` and `b`, default is 100
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! points, size `N`
  END FUNCTION Linspace_Real64

  MODULE PURE FUNCTION Linspace_Real32(a, b, N) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: a
    !! first point
    REAL(REAL32), INTENT(IN) :: b
    !! last point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
    !! number of points including `a` and `b`, default is 100
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! points, size `N`
  END FUNCTION Linspace_Real32
END INTERFACE LinSpace

!----------------------------------------------------------------------------
!                                                           Logspace@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Points evenly spaced on a logarithmic scale, REAL64 and
!   REAL32.
!
! Returns `N` points whose exponents are evenly spaced.
! The first point is `base**a`.
! The ratio of two consecutive points is constant.
!
! If `endPoint` is true, the last point is `base**b`.
! If `endPoint` is false, the result excludes `base**b`.
! The spacing of the exponents is then `(b - a) / N`.
!
! The function allocates the result.
! The defaults are `N = 100`, `endPoint = .TRUE.` and `base = 10`.
!
! Returns:
!   ans : REAL(REAL64) or REAL(REAL32), ALLOCATABLE, shape (N) - points
!
! Formula:
!   $$x_i = \mathrm{base}^{\,a + (i - 1)\,\Delta}, \qquad
!   i = 1, \ldots, N$$
!
!   where
!
!   $$\Delta = \frac{b - a}{N - 1} \ (\mathrm{endPoint\ true}), \qquad
!   \Delta = \frac{b - a}{N} \ (\mathrm{endPoint\ false})$$
!
! Examples
!
! - [test 1](|base|GridPointUtility/examples/Logspace_test_1.F90)
! - [test 2](|base|GridPointUtility/examples/Logspace_test_2.F90)
!   with `base` and `endPoint`
! - [test 3](|base|GridPointUtility/examples/Logspace_test_3.F90)
!   with the default `N`
!
! See also: [[Linspace]]

INTERFACE Logspace
  MODULE PURE FUNCTION Logspace_Real64(a, b, N, endPoint, base) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: a
    !! exponent of the first point
    REAL(REAL64), INTENT(IN) :: b
    !! exponent of the last point, used as is when `endPoint` is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
    !! number of points, default is 100
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: endPoint
    !! if true, the last point is `base**b`; default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: base
    !! base of the logarithmic scale, default is 10
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! points, size `N`
  END FUNCTION Logspace_Real64

  MODULE PURE FUNCTION Logspace_Real32(a, b, N, endPoint, base) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: a
    !! exponent of the first point
    REAL(REAL32), INTENT(IN) :: b
    !! exponent of the last point, used as is when `endPoint` is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
    !! number of points, default is 100
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: endPoint
    !! if true, the last point is `base**b`; default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: base
    !! base of the logarithmic scale, default is 10
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! points, size `N`
  END FUNCTION Logspace_Real32
END INTERFACE Logspace

!----------------------------------------------------------------------------
!                                                            MeshGrid@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Coordinates of the points of a 2D rectangular grid, REAL64
!   and REAL32.
!
! Builds the coordinates of a 2D rectangular grid from two grid
! vectors. The routine allocates `x` and `y`, or reshapes them, to the
! shape `(nx, ny)`. Here `nx = SIZE(xgv)` and `ny = SIZE(ygv)`.
!
! The point `(i, j)` has the coordinates `[x(i, j), y(i, j)]`.
! Each column of `x` is a copy of `xgv`.
! Each row of `y` is a copy of `ygv`.
!
! @note
! The first index runs along the x direction. This is matrix indexing,
! not the Cartesian indexing of Matlab.
! @endnote
!
! Formula:
!   $$x_{ij} = \mathrm{xgv}_i, \qquad y_{ij} = \mathrm{ygv}_j, \qquad
!   1 \le i \le n_x, \quad 1 \le j \le n_y$$
!
!   For example, if `xgv = [0, 1, 2]` and `ygv = [5, 6]`, then
!
!   $$x = \begin{pmatrix} 0 & 0 \\ 1 & 1 \\ 2 & 2 \end{pmatrix}, \qquad
!   y = \begin{pmatrix} 5 & 6 \\ 5 & 6 \\ 5 & 6 \end{pmatrix}$$
!
! Examples
!
! - [test 1](|base|GridPointUtility/examples/MeshGrid_test_1.F90)
! - [test 3](|base|GridPointUtility/examples/MeshGrid_test_3.F90)
!   with arrays that already have another shape

INTERFACE MeshGrid
  MODULE PURE SUBROUTINE MeshGrid2D_Real64(x, y, xgv, ygv)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: x(:, :)
    !! x coordinates, shape `(nx, ny)`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: y(:, :)
    !! y coordinates, shape `(nx, ny)`
    REAL(REAL64), INTENT(IN) :: xgv(:)
    !! grid vector in the x direction, `SIZE(xgv) = nx`
    REAL(REAL64), INTENT(IN) :: ygv(:)
    !! grid vector in the y direction, `SIZE(ygv) = ny`
  END SUBROUTINE MeshGrid2D_Real64

  MODULE PURE SUBROUTINE MeshGrid2D_Real32(x, y, xgv, ygv)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: x(:, :)
    !! x coordinates, shape `(nx, ny)`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: y(:, :)
    !! y coordinates, shape `(nx, ny)`
    REAL(REAL32), INTENT(IN) :: xgv(:)
    !! grid vector in the x direction, `SIZE(xgv) = nx`
    REAL(REAL32), INTENT(IN) :: ygv(:)
    !! grid vector in the y direction, `SIZE(ygv) = ny`
  END SUBROUTINE MeshGrid2D_Real32
END INTERFACE MeshGrid

!----------------------------------------------------------------------------
!                                                           MeshGrid@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-16
! summary: Coordinates of the points of a 3D rectangular grid, REAL64
!   and REAL32.
!
! Builds the coordinates of a 3D rectangular grid from three grid
! vectors. The routine allocates `x`, `y` and `z`, or reshapes them, to
! the shape `(nx, ny, nz)`. Here `nx`, `ny` and `nz` are the sizes of
! `xgv`, `ygv` and `zgv`.
!
! The point `(i, j, k)` has the coordinates
! `[x(i, j, k), y(i, j, k), z(i, j, k)]`.
! The first index runs along the x direction. The second runs along the
! y direction. The third runs along the z direction.
!
! Changes:
!   - 2026-12-12: The `REAL32` version returns the shape `(nx, ny, nz)`
!
! Formula:
!   $$x_{ijk} = \mathrm{xgv}_i, \qquad y_{ijk} = \mathrm{ygv}_j, \qquad
!   z_{ijk} = \mathrm{zgv}_k$$
!
! Examples
!
! - [test 2](|base|GridPointUtility/examples/MeshGrid_test_2.F90)
! - [test 4](|base|GridPointUtility/examples/MeshGrid_test_4.F90)
!   with `REAL32` arrays

INTERFACE MeshGrid
  MODULE PURE SUBROUTINE MeshGrid3D_Real64(x, y, z, xgv, ygv, zgv)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: x(:, :, :)
    !! x coordinates, shape `(nx, ny, nz)`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: y(:, :, :)
    !! y coordinates, shape `(nx, ny, nz)`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: z(:, :, :)
    !! z coordinates, shape `(nx, ny, nz)`
    REAL(REAL64), INTENT(IN) :: xgv(:)
    !! grid vector in the x direction, `SIZE(xgv) = nx`
    REAL(REAL64), INTENT(IN) :: ygv(:)
    !! grid vector in the y direction, `SIZE(ygv) = ny`
    REAL(REAL64), INTENT(IN) :: zgv(:)
    !! grid vector in the z direction, `SIZE(zgv) = nz`
  END SUBROUTINE MeshGrid3D_Real64

  MODULE PURE SUBROUTINE MeshGrid3D_Real32(x, y, z, xgv, ygv, zgv)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: x(:, :, :)
    !! x coordinates, shape `(nx, ny, nz)`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: y(:, :, :)
    !! y coordinates, shape `(nx, ny, nz)`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: z(:, :, :)
    !! z coordinates, shape `(nx, ny, nz)`
    REAL(REAL32), INTENT(IN) :: xgv(:)
    !! grid vector in the x direction, `SIZE(xgv) = nx`
    REAL(REAL32), INTENT(IN) :: ygv(:)
    !! grid vector in the y direction, `SIZE(ygv) = ny`
    REAL(REAL32), INTENT(IN) :: zgv(:)
    !! grid vector in the z direction, `SIZE(zgv) = nz`
  END SUBROUTINE MeshGrid3D_Real32
END INTERFACE MeshGrid

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GridPointUtility
