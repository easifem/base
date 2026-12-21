!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Testing GetTotalInDOF_Tetrahedron for orders 0 to 6

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: GetTotalInDOF_Tetrahedron
IMPLICIT NONE

! number of cell nodes for orders 0 to 6
INTEGER(I4B), PARAMETER :: expected(0:6) = [0, 0, 0, 0, 1, 4, 10]
INTEGER(I4B) :: p, n

DO p = 0, 6
  n = GetTotalInDOF_Tetrahedron(order=p, baseContinuity="H1", &
                                baseInterpolation="Lagrange")
  CALL OK(n .EQ. expected(p), "order "//ToString(p))
END DO

END PROGRAM main
