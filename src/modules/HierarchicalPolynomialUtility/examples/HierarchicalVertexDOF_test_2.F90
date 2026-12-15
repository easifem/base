!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Vertex DOF of higher order elements count only vertices.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE HierarchicalPolynomialUtility, ONLY: HierarchicalVertexDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B) :: ndof

ndof = HierarchicalVertexDOF(elemType=Line3)
CALL OK(ndof == 2, "HierarchicalVertexDOF: Line3 has 2 vertices")

ndof = HierarchicalVertexDOF(elemType=Triangle6)
CALL OK(ndof == 3, "HierarchicalVertexDOF: Triangle6 has 3 vertices")

ndof = HierarchicalVertexDOF(elemType=Quadrangle9)
CALL OK(ndof == 4, "HierarchicalVertexDOF: Quadrangle9 has 4 vertices")

ndof = HierarchicalVertexDOF(elemType=Hexahedron27)
CALL OK(ndof == 8, "HierarchicalVertexDOF: Hexahedron27 has 8 vertices")
END PROGRAM main
