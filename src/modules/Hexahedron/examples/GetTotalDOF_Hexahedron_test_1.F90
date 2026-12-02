!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetTotalDOF_Hexahedron, total Lagrange DOF on a
! hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetTotalDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 1 has the 8 vertices only
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalDOF_Hexahedron(order=1_I4B, baseContinuity="H1", &
                             baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 8_I4B, "order 1: 8 DOF")
END BLOCK

! Test 2: order p has (p + 1)**3 DOF
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalDOF_Hexahedron(order=3_I4B, baseContinuity="H1", &
                             baseInterpolation="LAGRANGE")
  CALL OK(n .EQ. 64_I4B, "order 3: 64 DOF")
END BLOCK

END PROGRAM main
