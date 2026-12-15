!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing GetTotalDOF for all element topologies

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle6
USE InterpolationUtility, ONLY: GetTotalDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: elems(7) = [Line, Triangle, Quadrangle, &
                                       Tetrahedron, Hexahedron, Prism, &
                                       Pyramid]

! Test 1: order 0 has one DOF (the constant)
BLOCK
  CALL OK(ALL(GetAll(0_I4B) .EQ. 1_I4B), "order 0 gives 1 DOF")
END BLOCK

! Test 2: order 1 has one DOF per vertex
BLOCK
  CALL OK(ALL(GetAll(1_I4B) .EQ. [2, 3, 4, 4, 8, 6, 5]), &
          "order 1 gives the number of vertices")
END BLOCK

! Test 3: order 2
BLOCK
  CALL OK(ALL(GetAll(2_I4B) .EQ. [3, 6, 9, 10, 27, 18, 14]), &
          "order 2 for all topologies")
END BLOCK

! Test 4: order 3
BLOCK
  CALL OK(ALL(GetAll(3_I4B) .EQ. [4, 10, 16, 20, 64, 40, 30]), &
          "order 3 for all topologies")
END BLOCK

! Test 5: only the topology of elemType matters, not its own order
BLOCK
  CALL OK(GetOne(Line3, 1_I4B) .EQ. 2_I4B, "Line3 is a line")
  CALL OK(GetOne(Triangle6, 1_I4B) .EQ. 3_I4B, "Triangle6 is a triangle")
  CALL OK(GetOne(Quadrangle9, 1_I4B) .EQ. 4_I4B, &
          "Quadrangle9 is a quadrangle")
  CALL OK(GetOne(Tetrahedron10, 1_I4B) .EQ. 4_I4B, &
          "Tetrahedron10 is a tetrahedron")
  CALL OK(GetOne(Hexahedron27, 1_I4B) .EQ. 8_I4B, &
          "Hexahedron27 is a hexahedron")
END BLOCK

! Test 6: an unknown element type gives -1
BLOCK
  CALL OK(GetOne(-100_I4B, 1_I4B) .EQ. -1_I4B, &
          "unknown element type gives -1")
END BLOCK

CONTAINS

FUNCTION GetOne(elemType, order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B) :: ans
  ans = GetTotalDOF(elemType=elemType, order=order, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
END FUNCTION GetOne

FUNCTION GetAll(order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B) :: ans(SIZE(elems))
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(elems)
    ans(ii) = GetOne(elems(ii), order)
  END DO
END FUNCTION GetAll

END PROGRAM main
