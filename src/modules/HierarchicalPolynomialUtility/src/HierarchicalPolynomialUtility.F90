! This program is a part of EASIFEM library
! Copyright (C) 2020-2021 Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical DOFs and evaluate hierarchical basis functions.
!
! This module counts the hierarchical degrees of freedom (DOF) of an
! element. It also evaluates the hierarchical basis functions and their
! gradients at given points.
!
! The DOF of an element are split by entity: vertices, edges, faces and
! the cell interior. Each entity has its own polynomial order. Each edge,
! face and cell also has an orientation code.
!
! @note
! The DOF counting routines cover Line, Triangle, Quadrangle,
! Tetrahedron, Hexahedron, Prism and Pyramid. The evaluation routines
! cover only Line, Triangle and Quadrangle.
! @endnote
!
! Formula:
!   $$N=N_v+N_e+N_f+N_c$$

MODULE HierarchicalPolynomialUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: HierarchicalDOF
PUBLIC :: HierarchicalVertexDOF
PUBLIC :: HierarchicalEdgeDOF
PUBLIC :: HierarchicalFaceDOF
PUBLIC :: HierarchicalCellDOF

PUBLIC :: HierarchicalEvalAll_
PUBLIC :: HierarchicalEvalAll

PUBLIC :: HierarchicalGradientEvalAll_
PUBLIC :: HierarchicalGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical total degrees of freedom.
!
! Returns the total number of hierarchical DOF of an element.
! The total is the sum of the vertex, cell, face and edge DOF.
!
! The vertex DOF are always counted.
! Each other part is counted only if its order argument is present.
!
! @note
! Pass the order arrays that suit `elemType`. For example, a Triangle
! needs `cellOrder` and `faceOrder`. A Tetrahedron needs all three.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - total number of DOF
!
! Formula:
!   $$N=N_v+N_e+N_f+N_c$$
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalDOF_test_1.F90)
!
! See also: [[HierarchicalVertexDOF]], [[HierarchicalEdgeDOF]],
! [[HierarchicalFaceDOF]], [[HierarchicalCellDOF]]

INTERFACE
  MODULE PURE FUNCTION HierarchicalDOF(elemType, cellOrder, faceOrder, &
                                       edgeOrder) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order, see [[HierarchicalCellDOF]] for its size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face orders, one column per face, see [[HierarchicalFaceDOF]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge orders, one per edge, see [[HierarchicalEdgeDOF]]
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION HierarchicalDOF
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical vertex degrees of freedom.
!
! Returns the number of vertex DOF of an element.
! It equals the number of vertices of `elemType`.
! Each vertex has one DOF.
! The routine uses the topology of `elemType`, so the order of the
! element does not matter. For example, `Line2` and `Line3` both
! give 2.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex DOF
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalVertexDOF_test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalVertexDOF_test_2.F90)
!
! See also: [[HierarchicalDOF]]

INTERFACE
  MODULE PURE FUNCTION HierarchicalVertexDOF(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! number of vertex degrees of freedom
  END FUNCTION HierarchicalVertexDOF
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical edge interior degrees of freedom.
!
! Returns the number of DOF inside all edges of a 3D element.
! It adds up the interior DOF of each edge, using the order of that edge.
!
! The result is zero for Point, Line, Triangle and Quadrangle elements.
! For Triangle and Quadrangle, [[HierarchicalFaceDOF]] counts the edges.
!
! Returns:
!   ans : INTEGER(I4B) - number of edge interior DOF
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalEdgeDOF_test_1.F90)
!
! See also: [[HierarchicalDOF]]

INTERFACE
  MODULE PURE FUNCTION HierarchicalEdgeDOF(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! order of each edge
    !! SIZE(order) is at least the total number of edges of the element
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! number of edge interior degrees of freedom
  END FUNCTION HierarchicalEdgeDOF
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical face interior degrees of freedom.
!
! Returns the number of DOF inside all faces of an element.
! It adds up the interior DOF of each face, using the order of that face.
!
! For a 2D element, the faces are its edges. For a 3D element, the faces
! are triangles or quadrangles.
!
! The result is zero for Point and Line.
! A face with an order below 1 has no interior DOF.
!
! @note
! `order` has one column per face. Its rows depend on the element.
!
! 1. Triangle, Quadrangle and Tetrahedron use row 1 only.
! 2. Hexahedron uses rows 1 and 2, the orders along the two directions.
! 3. Prism and Pyramid use row 1 for a triangle face. They use rows 1
!    and 2 for a quadrangle face.
! @endnote
!
! The faces of a Prism are: 1 and 5 triangles, 2 to 4 quadrangles.
! The faces of a Pyramid are: 1 quadrangle, 2 to 5 triangles.
!
! Returns:
!   ans : INTEGER(I4B) - number of face interior DOF
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalFaceDOF_test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalFaceDOF_test_2.F90)
! - [test 3](|base|HierarchicalPolynomialUtility/examples/HierarchicalFaceDOF_test_3.F90)
!
! See also: [[HierarchicalDOF]]

INTERFACE
  MODULE PURE FUNCTION HierarchicalFaceDOF(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order(:, :)
    !! face orders, one column per face
    !! columns needed: 3 Triangle, 4 Quadrangle, 4 Tetrahedron,
    !! 6 Hexahedron, 5 Prism, 5 Pyramid
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! number of face interior degrees of freedom
  END FUNCTION HierarchicalFaceDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                       HierarchicalCellDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count hierarchical cell interior degrees of freedom.
!
! Returns the number of DOF inside the cell of an element.
! The result is zero for a Point.
!
! The size of `order` depends on the element.
!
! 1. Line, Triangle, Tetrahedron, Prism and Pyramid: one order.
! 2. Quadrangle: two orders, one per direction.
! 3. Hexahedron: three orders, one per direction.
!
! If any order the element uses is below 1, the result is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of cell interior DOF
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalCellDOF_test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalCellDOF_test_2.F90)
!
! See also: [[HierarchicalDOF]]

INTERFACE
  MODULE PURE FUNCTION HierarchicalCellDOF(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! cell order
    !! SIZE(order) is 1, 2 or 3, see the description
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! number of cell interior degrees of freedom
  END FUNCTION HierarchicalCellDOF
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate hierarchical element basis functions.
!
! Returns the values of all hierarchical basis functions of an element
! at the points `xij`. Each column of `xij` is one point.
!
! The result has one row per point and one column per basis function.
! [[HierarchicalDOF]] gives the number of columns.
!
! Supported elements are Line, Triangle and Quadrangle.
! For any other element, the routine prints an error.
! It still allocates `ans` with the size above, and all its values are 0.
!
! The element type decides which orders and orientations the routine reads.
!
! 1. Line: `cellOrder(1)` and `cellOrient(1)`.
! 2. Triangle: `cellOrder(1)` and `cellOrient(1:2)`, plus row 1 and
!    columns 1 to 3 of `faceOrder` and `faceOrient`.
! 3. Quadrangle: `cellOrder(1:2)` and `cellOrient(1:3)`, plus row 1 and
!    columns 1 to 4 of `faceOrder` and `faceOrient`.
!
! The columns of `faceOrder` and `faceOrient` are the edges of the element.
! For a Quadrangle, they are the bottom, right, top and left edges.
! The routine ignores `edgeOrder` and `edgeOrient`.
!
! An edge orientation is 1 or -1. The value 1 is the default direction.
! The meaning of `cellOrient` depends on the element.
!
! 1. Line: the entry is 1 or -1. The default is `[1]`.
! 2. Triangle: entry 1 is a rotation, 0, 1 or 2. Entry 2 is 1 or -1, and
!    -1 reflects the cell. The default is `[0, 1]`.
! 3. Quadrangle: entries 1 and 2 are the signs of the two directions. If
!    entry 3 is negative, the two cell orders swap roles. The default is
!    `[1, 1, 1]`.
!
! @note
! In debug builds, the routine checks the sizes in the list above.
! `faceOrder` and `faceOrient` need one row. If an array is missing or
! too short, the routine prints an error and returns.
! @endnote
!
! @note
! For a Quadrangle with `domainName="UNIT"`, the routine maps `xij` to
! $[-1, 1]^2$ before it evaluates the basis.
! @endnote
!
! @note
! The order and orientation arrays that the element uses must be present.
! The others can be left out.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - basis values, SIZE(ans, 1) = SIZE(xij, 2)
!
! Formula:
!   $$u(x)=\sum_a u_a\phi_a(x)$$
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll_test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll_test_2.F90)
! - [test 3](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll_test_3.F90)
!
! See also: [[HierarchicalEvalAll_]], [[HierarchicalGradientEvalAll]]

INTERFACE
  MODULE FUNCTION HierarchicalEvalAll(elemType, xij, domainName, &
                    cellOrder, faceOrder, edgeOrder, cellOrient, faceOrient, &
                                      edgeOrient) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation, one point per column.
    !! xij(1, :) is x coord.
    !! xij(2, :) is y coord.
    !! xij(3, :) is z coord.
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face order, needed for 2D and 3D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge order, needed for 3D elements only
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! basis values at the points, ans(point, basis function)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! edge orientation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! face orientation, needed for 2D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation, always needed
  END FUNCTION HierarchicalEvalAll
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate hierarchical element basis functions.
!
! Computes the values of all hierarchical basis functions of an element
! at the points `xij`. Each column of `xij` is one point.
!
! The values go into the preallocated array `ans`.
! The routine never allocates. It returns the used part of `ans` in
! `nrow` and `ncol`.
!
! Supported elements are Line, Triangle and Quadrangle.
! For any other element, the routine prints an error. It does not set the
! values of `ans`.
!
! The element type decides which orders and orientations the routine reads.
!
! 1. Line: `cellOrder(1)` and `cellOrient(1)`.
! 2. Triangle: `cellOrder(1)` and `cellOrient(1:2)`, plus row 1 and
!    columns 1 to 3 of `faceOrder` and `faceOrient`.
! 3. Quadrangle: `cellOrder(1:2)` and `cellOrient(1:3)`, plus row 1 and
!    columns 1 to 4 of `faceOrder` and `faceOrient`.
!
! The columns of `faceOrder` and `faceOrient` are the edges of the element.
! For a Quadrangle, they are the bottom, right, top and left edges.
! The routine ignores `edgeOrder` and `edgeOrient`.
!
! An edge orientation is 1 or -1. The value 1 is the default direction.
! The meaning of `cellOrient` depends on the element.
!
! 1. Line: the entry is 1 or -1. The default is `[1]`.
! 2. Triangle: entry 1 is a rotation, 0, 1 or 2. Entry 2 is 1 or -1, and
!    -1 reflects the cell. The default is `[0, 1]`.
! 3. Quadrangle: entries 1 and 2 are the signs of the two directions. If
!    entry 3 is negative, the two cell orders swap roles. The default is
!    `[1, 1, 1]`.
!
! @note
! In debug builds, the routine checks the sizes in the list above.
! `faceOrder` and `faceOrient` need one row. If an array is missing or
! too short, the routine prints an error and returns.
! @endnote
!
! @note
! For a Quadrangle with `domainName="UNIT"`, the routine maps `xij` to
! $[-1, 1]^2$ before it evaluates the basis.
! @endnote
!
! @note
! The order and orientation arrays that the element uses must be present.
! @endnote
!
! Formula:
!   $$u(x)=\sum_a u_a\phi_a(x)$$
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll__test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll__test_2.F90)
! - [test 3](|base|HierarchicalPolynomialUtility/examples/HierarchicalEvalAll__test_3.F90)
!
! See also: [[HierarchicalEvalAll]], [[HierarchicalGradientEvalAll_]]

INTERFACE
  MODULE SUBROUTINE HierarchicalEvalAll_(elemType, xij, ans, nrow, &
                          ncol, domainName, cellOrder, faceOrder, edgeOrder, &
                                         cellOrient, faceOrient, edgeOrient)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation, one point per column.
    !! xij(1, :) is x coord.
    !! xij(2, :) is y coord.
    !! xij(3, :) is z coord.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values at the points.
    !! The indices are point and basis function.
    !! The size must be at least `SIZE(xij, 2)` by `HierarchicalDOF`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! nrow is the number of points, SIZE(xij, 2).
    !! ncol is the number of basis functions.
    !! Both are zero if the element is not supported.
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face order, needed for 2D and 3D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge order, needed for 3D elements only
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! orientation of cell
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of face
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! edge orientation
  END SUBROUTINE HierarchicalEvalAll_
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate gradients of hierarchical element basis functions.
!
! Returns the gradients of all hierarchical basis functions of an
! element at the points `xij`. Each column of `xij` is one point.
!
! The result is a 3D array. Its first index is the point.
! Its second index is the basis function.
! Its third index is the coordinate direction.
! The number of directions is the dimension of the element.
!
! Supported elements are Line, Triangle and Quadrangle.
! For any other element, the routine prints an error.
! It still allocates `ans` with the size above, and all its values are 0.
!
! The element type decides which orders and orientations the routine reads.
!
! 1. Line: `cellOrder(1)` and `cellOrient(1)`.
! 2. Triangle: `cellOrder(1)` and `cellOrient(1:2)`, plus row 1 and
!    columns 1 to 3 of `faceOrder` and `faceOrient`.
! 3. Quadrangle: `cellOrder(1:2)` and `cellOrient(1:3)`, plus row 1 and
!    columns 1 to 4 of `faceOrder` and `faceOrient`.
!
! The columns of `faceOrder` and `faceOrient` are the edges of the element.
! For a Quadrangle, they are the bottom, right, top and left edges.
! The routine ignores `edgeOrder` and `edgeOrient`.
!
! An edge orientation is 1 or -1. The value 1 is the default direction.
! The meaning of `cellOrient` depends on the element.
!
! 1. Line: the entry is 1 or -1. The default is `[1]`.
! 2. Triangle: entry 1 is a rotation, 0, 1 or 2. Entry 2 is 1 or -1, and
!    -1 reflects the cell. The default is `[0, 1]`.
! 3. Quadrangle: entries 1 and 2 are the signs of the two directions. If
!    entry 3 is negative, the two cell orders swap roles. The default is
!    `[1, 1, 1]`.
!
! @note
! In debug builds, the routine checks the sizes in the list above.
! `faceOrder` and `faceOrient` need one row. If an array is missing or
! too short, the routine prints an error and returns.
! @endnote
!
! @note
! For a Quadrangle with `domainName="UNIT"`, the routine maps `xij` to
! $[-1, 1]^2$ and scales the gradients by 2.
! @endnote
!
! @note
! The order and orientation arrays that the element uses must be present.
! The others can be left out.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - gradient values, SIZE(ans, 1) = SIZE(xij, 2)
!
! Formula:
!   $$\nabla u(x)=\sum_a u_a\nabla\phi_a(x)$$
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll_test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll_test_2.F90)
! - [test 3](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll_test_3.F90)
!
! See also: [[HierarchicalGradientEvalAll_]], [[HierarchicalEvalAll]]

INTERFACE
  MODULE FUNCTION HierarchicalGradientEvalAll(elemType, xij, &
        domainName, cellOrder, faceOrder, edgeOrder, cellOrient, faceOrient, &
                                              edgeOrient) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation, one point per column.
    !! xij(1, :) is x coord.
    !! xij(2, :) is y coord.
    !! xij(3, :) is z coord.
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face order, needed for 2D and 3D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge order, needed for 3D elements only
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! gradients at the points.
    !! The indices are point, basis function and direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! edge orientation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! face orientation, needed for 2D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation, always needed
  END FUNCTION HierarchicalGradientEvalAll
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate gradients of hierarchical element basis functions.
!
! Computes the gradients of all hierarchical basis functions of an
! element at the points `xij`. Each column of `xij` is one point.
!
! The values go into the preallocated 3D array `ans`.
! Its first index is the point.
! Its second index is the basis function.
! Its third index is the coordinate direction.
! The routine never allocates. It returns the used part of `ans` in
! `dim1`, `dim2` and `dim3`.
!
! Supported elements are Line, Triangle and Quadrangle.
! For any other element, the routine prints an error. It does not set the
! values of `ans`, and `dim1`, `dim2` and `dim3` are 0.
!
! The element type decides which orders and orientations the routine reads.
!
! 1. Line: `cellOrder(1)` and `cellOrient(1)`.
! 2. Triangle: `cellOrder(1)` and `cellOrient(1:2)`, plus row 1 and
!    columns 1 to 3 of `faceOrder` and `faceOrient`.
! 3. Quadrangle: `cellOrder(1:2)` and `cellOrient(1:3)`, plus row 1 and
!    columns 1 to 4 of `faceOrder` and `faceOrient`.
!
! The columns of `faceOrder` and `faceOrient` are the edges of the element.
! For a Quadrangle, they are the bottom, right, top and left edges.
! The routine ignores `edgeOrder` and `edgeOrient`.
!
! An edge orientation is 1 or -1. The value 1 is the default direction.
! The meaning of `cellOrient` depends on the element.
!
! 1. Line: the entry is 1 or -1. The default is `[1]`.
! 2. Triangle: entry 1 is a rotation, 0, 1 or 2. Entry 2 is 1 or -1, and
!    -1 reflects the cell. The default is `[0, 1]`.
! 3. Quadrangle: entries 1 and 2 are the signs of the two directions. If
!    entry 3 is negative, the two cell orders swap roles. The default is
!    `[1, 1, 1]`.
!
! @note
! In debug builds, the routine checks the sizes in the list above.
! `faceOrder` and `faceOrient` need one row. If an array is missing or
! too short, the routine prints an error and returns.
! @endnote
!
! @note
! For a Quadrangle with `domainName="UNIT"`, the routine maps `xij` to
! $[-1, 1]^2$ and scales the gradients by 2.
! @endnote
!
! @note
! The order and orientation arrays that the element uses must be present.
! @endnote
!
! Formula:
!   $$\nabla u(x)=\sum_a u_a\nabla\phi_a(x)$$
!
! Examples
!
! - [test 1](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll__test_1.F90)
! - [test 2](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll__test_2.F90)
! - [test 3](|base|HierarchicalPolynomialUtility/examples/HierarchicalGradientEvalAll__test_3.F90)
!
! See also: [[HierarchicalGradientEvalAll]], [[HierarchicalEvalAll_]]

INTERFACE
  MODULE SUBROUTINE HierarchicalGradientEvalAll_(elemType, xij, ans, &
              dim1, dim2, dim3, domainName, cellOrder, faceOrder, edgeOrder, &
                                           cellOrient, faceOrient, edgeOrient)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation, one point per column.
    !! xij(1, :) is x coord.
    !! xij(2, :) is y coord.
    !! xij(3, :) is z coord.
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients at the points.
    !! The indices are point, basis function and direction.
    !! The size must be at least `SIZE(xij, 2)` by `HierarchicalDOF`
    !! by the dimension of the element.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! `dim1` is the number of points, `SIZE(xij, 2)`.
    !! `dim2` is the number of basis functions.
    !! `dim3` is the number of coordinate directions.
    !! All three are zero if the element is not supported.
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face order, needed for 2D and 3D elements
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge order, needed for 3D elements only
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! orientation of cell
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of face
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! edge orientation
  END SUBROUTINE HierarchicalGradientEvalAll_
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HierarchicalPolynomialUtility
