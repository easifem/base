!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: GetTotalInDOF returns -1 for an unknown element type

PROGRAM main
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: GetTotalDOF
USE InterpolationUtility, ONLY: GetTotalInDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: unknown element type gives -1
BLOCK
  INTEGER(I4B) :: n
  n = GetTotalInDOF(elemType=-100_I4B, order=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. -1_I4B, "unknown element type gives -1")
END BLOCK

! Test 2: same result as GetTotalDOF for an unknown element type
BLOCK
  INTEGER(I4B) :: n, m
  n = GetTotalInDOF(elemType=-100_I4B, order=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange")
  m = GetTotalDOF(elemType=-100_I4B, order=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. m, "same as GetTotalDOF for unknown element type")
END BLOCK

END PROGRAM main
