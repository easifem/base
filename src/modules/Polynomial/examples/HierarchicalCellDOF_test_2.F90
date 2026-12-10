!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Cell DOF is zero if an order is below 1.

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE HierarchicalPolynomialUtility, ONLY: HierarchicalCellDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B) :: ndof

! Test 1: order 0 gives no cell DOF
ndof = HierarchicalCellDOF(elemType=Triangle, order=[0_I4B])
CALL OK(ndof == 0, "Triangle, order 0")

ndof = HierarchicalCellDOF(elemType=Quadrangle, order=[0_I4B, 0_I4B])
CALL OK(ndof == 0, "Quadrangle, orders (0, 0)")

ndof = HierarchicalCellDOF(elemType=Tetrahedron, order=[0_I4B])
CALL OK(ndof == 0, "Tetrahedron, order 0")

ndof = HierarchicalCellDOF(elemType=Hexahedron, &
                           order=[0_I4B, 0_I4B, 0_I4B])
CALL OK(ndof == 0, "Hexahedron, orders (0, 0, 0)")

ndof = HierarchicalCellDOF(elemType=Prism, order=[0_I4B])
CALL OK(ndof == 0, "Prism, order 0")

ndof = HierarchicalCellDOF(elemType=Pyramid, order=[0_I4B])
CALL OK(ndof == 0, "Pyramid, order 0")

! Test 2: one order 0 among the directions gives no cell DOF
ndof = HierarchicalCellDOF(elemType=Quadrangle, order=[0_I4B, 2_I4B])
CALL OK(ndof == 0, "Quadrangle, orders (0, 2)")

ndof = HierarchicalCellDOF(elemType=Hexahedron, &
                           order=[2_I4B, 0_I4B, 2_I4B])
CALL OK(ndof == 0, "Hexahedron, orders (2, 0, 2)")

! Test 3: orders above 1 still count
ndof = HierarchicalCellDOF(elemType=Triangle, order=[3_I4B])
CALL OK(ndof == 1, "Triangle, order 3")

ndof = HierarchicalCellDOF(elemType=Quadrangle, order=[2_I4B, 3_I4B])
CALL OK(ndof == 2, "Quadrangle, orders (2, 3)")
END PROGRAM main
