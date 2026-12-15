!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Face DOF of Prism and Pyramid.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE HierarchicalPolynomialUtility, ONLY: HierarchicalFaceDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B) :: ndof
INTEGER(I4B) :: order(2, 5)

! Order 2: a triangle face has 0 DOF, a quadrangle face has 1.
order = 2
ndof = HierarchicalFaceDOF(elemType=Prism, order=order)
CALL OK(ndof == 3, "HierarchicalFaceDOF: Prism, order 2")

ndof = HierarchicalFaceDOF(elemType=Pyramid, order=order)
CALL OK(ndof == 1, "HierarchicalFaceDOF: Pyramid, order 2")

! Order 3: a triangle face has 1 DOF, a quadrangle face has 4.
order = 3
ndof = HierarchicalFaceDOF(elemType=Prism, order=order)
CALL OK(ndof == 14, "HierarchicalFaceDOF: Prism, order 3")

ndof = HierarchicalFaceDOF(elemType=Pyramid, order=order)
CALL OK(ndof == 8, "HierarchicalFaceDOF: Pyramid, order 3")
END PROGRAM main
