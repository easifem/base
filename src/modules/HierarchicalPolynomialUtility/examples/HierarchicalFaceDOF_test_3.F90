!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Face DOF is zero for faces with an order below 1.

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Tetrahedron
USE HierarchicalPolynomialUtility, ONLY: HierarchicalFaceDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B) :: ndof
INTEGER(I4B) :: order(2, 6)

! Test 1: order 0 on all faces gives no face DOF
order = 0
ndof = HierarchicalFaceDOF(elemType=Tetrahedron, order=order)
CALL OK(ndof == 0, "Tetrahedron, order 0")

ndof = HierarchicalFaceDOF(elemType=Hexahedron, order=order)
CALL OK(ndof == 0, "Hexahedron, order 0")

ndof = HierarchicalFaceDOF(elemType=Prism, order=order)
CALL OK(ndof == 0, "Prism, order 0")

ndof = HierarchicalFaceDOF(elemType=Pyramid, order=order)
CALL OK(ndof == 0, "Pyramid, order 0")

! Test 2: a quadrangle face with orders (0, 2) has no DOF.
! The other five faces have orders (2, 2) and one DOF each.
order = 2
order(1, 1) = 0
ndof = HierarchicalFaceDOF(elemType=Hexahedron, order=order)
CALL OK(ndof == 5, "Hexahedron, face 1 with orders (0, 2)")

! Test 3: a triangle face with order 0 has no DOF.
! The other three faces have order 3 and one DOF each.
order = 3
order(1, 2) = 0
ndof = HierarchicalFaceDOF(elemType=Tetrahedron, order=order)
CALL OK(ndof == 3, "Tetrahedron, face 2 with order 0")
END PROGRAM main
