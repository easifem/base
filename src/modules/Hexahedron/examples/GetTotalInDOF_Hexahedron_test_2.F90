!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing GetTotalInDOF_Hexahedron with order 0, the result is 0

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetTotalInDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 0 in all directions
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalInDOF_Hexahedron(order=0_I4B, baseContinuity="H1", &
                               baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 0_I4B, "order 0: 0")
END BLOCK

! Test 2: order 0 in some directions
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalInDOF_Hexahedron(p=0_I4B, q=3_I4B, r=3_I4B, &
                               baseContinuity="H1", &
                               baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 0_I4B, "p=0, q=3, r=3: 0")
  n = GetTotalInDOF_Hexahedron(p=0_I4B, q=0_I4B, r=3_I4B, &
                               baseContinuity="H1", &
                               baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 0_I4B, "p=0, q=0, r=3: 0")
END BLOCK

END PROGRAM main
