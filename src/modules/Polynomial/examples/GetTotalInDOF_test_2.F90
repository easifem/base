!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing GetTotalInDOF for all element topologies

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle6
USE InterpolationUtility, ONLY: GetTotalInDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: elems(7) = [Line, Triangle, Quadrangle, &
                                       Tetrahedron, Hexahedron, Prism, &
                                       Pyramid]

! Test 1: order 1 has vertex DOFs only
BLOCK
  CALL OK(ALL(GetAll(1_I4B) .EQ. 0_I4B), "order 1 has no interior DOF")
END BLOCK

! Test 2: order 2
BLOCK
  CALL OK(ALL(GetAll(2_I4B) .EQ. [1, 0, 1, 0, 1, 0, 0]), &
          "order 2 for all topologies")
END BLOCK

! Test 3: order 3
BLOCK
  CALL OK(ALL(GetAll(3_I4B) .EQ. [2, 1, 4, 0, 8, 2, 1]), &
          "order 3 for all topologies")
END BLOCK

! Test 4: order 4
BLOCK
  CALL OK(ALL(GetAll(4_I4B) .EQ. [3, 3, 9, 1, 27, 9, 5]), &
          "order 4 for all topologies")
END BLOCK

! Test 5: a point has no interior DOF
BLOCK
  CALL OK(GetOne(Point, 1_I4B) .EQ. 0_I4B, "Point has no interior DOF")
END BLOCK

! Test 6: a line of order 0 has no interior DOF
BLOCK
  CALL OK(GetOne(Line, 0_I4B) .EQ. 0_I4B, "Line of order 0")
END BLOCK

! Test 7: only the topology of elemType matters, not its own order
BLOCK
  CALL OK(GetOne(Line3, 3_I4B) .EQ. 2_I4B, "Line3 is a line")
  CALL OK(GetOne(Triangle6, 3_I4B) .EQ. 1_I4B, "Triangle6 is a triangle")
  CALL OK(GetOne(Quadrangle9, 3_I4B) .EQ. 4_I4B, &
          "Quadrangle9 is a quadrangle")
  CALL OK(GetOne(Hexahedron27, 3_I4B) .EQ. 8_I4B, &
          "Hexahedron27 is a hexahedron")
END BLOCK

CONTAINS

FUNCTION GetOne(elemType, order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B) :: ans
  ans = GetTotalInDOF(elemType=elemType, order=order, &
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
