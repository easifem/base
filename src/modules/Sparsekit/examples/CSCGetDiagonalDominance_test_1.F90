!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the diagonally dominant rows and columns

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCGetDiagonalDominance
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(6), ao(6), ddomc, ddomr
INTEGER(I4B) :: ja(6), ia(4), jao(6), iao(4)

! Test 1: all columns are dominant, but row 2 is not: 5 < 2 + 4
!   | 4 1 0 |
!   | 2 5 4 |
!   | 0 0 6 |
a = [4.0_DFP, 2.0_DFP, 1.0_DFP, 5.0_DFP, 4.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
ao = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, 4.0_DFP, 6.0_DFP]
jao = [1, 2, 1, 2, 3, 3]
iao = [1, 3, 6, 7]
CALL CSCGetDiagonalDominance(3, .FALSE., .TRUE., a, ja, ia, ao, jao, iao, &
  ddomc, ddomr)
CALL OK(ABS(ddomc - 1.0_DFP) .LT. tol, "columns")
CALL OK(ABS(ddomr - 2.0_DFP/3.0_DFP) .LT. tol, "rows")

! Test 2: only the pattern is given
CALL CSCGetDiagonalDominance(3, .FALSE., .FALSE., a, ja, ia, ao, jao, iao, &
  ddomc, ddomr)
CALL OK(ABS(ddomc) + ABS(ddomr) .LT. tol, "pattern only: zero")

! Test 3: a symmetric matrix. The arrays contain its lower triangle.
! Only row 1 is dominant.
!   | 2 1 0 |
!   | 1 2 3 |
!   | 0 3 1 |
a(1:5) = [2.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP]
ja(1:5) = [1, 2, 2, 3, 3]
ia = [1, 3, 5, 6]
ao(1:5) = [2.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP]
jao(1:5) = [1, 1, 2, 2, 3]
iao = [1, 2, 4, 6]
CALL CSCGetDiagonalDominance(3, .TRUE., .TRUE., a, ja, ia, ao, jao, iao, &
  ddomc, ddomr)
CALL OK(ABS(ddomc - 1.0_DFP/3.0_DFP) .LT. tol, "symmetric: columns")
CALL OK(ABS(ddomr - 1.0_DFP/3.0_DFP) .LT. tol, "symmetric: rows")

END PROGRAM main
