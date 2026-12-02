!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetTotalInDOF_Hexahedron, DOF strictly inside a
! hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetTotalInDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: same order in all directions, (order - 1)**3
BLOCK
  INTEGER(I4B) :: n1, n3

  n1 = GetTotalInDOF_Hexahedron(order=1_I4B, baseContinuity="H1", &
                                baseInterpolation="LAGRANGE")
  n3 = GetTotalInDOF_Hexahedron(order=3_I4B, baseContinuity="H1", &
                                baseInterpolation="LAGRANGE")
  CALL OK(n1 .EQ. 0_I4B, "order 1: no interior DOF")
  CALL OK(n3 .EQ. 8_I4B, "order 3: 8 interior DOF")
END BLOCK

! Test 2: orders p, q, r give (p - 1) * (q - 1) * (r - 1)
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalInDOF_Hexahedron(p=2_I4B, q=3_I4B, r=4_I4B, &
                               baseContinuity="H1", &
                               baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 6_I4B, "p=2, q=3, r=4: 6 interior DOF")
END BLOCK

END PROGRAM main
