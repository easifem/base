!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Compute the Frobenius norm of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE Sparsekit, ONLY: CSRGetFrobeniusNorm
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 |
!     | 2 4 |
REAL(DFP) :: fnorm

! Test 1: all elements are stored. The norm is SQRT(1 + 4 + 4 + 16).
CALL CSRGetFrobeniusNorm(2, .FALSE., [1.0_DFP, 2.0_DFP, 2.0_DFP, 4.0_DFP], &
  [1, 2, 1, 2], [1, 3, 5], fnorm)
CALL OK(ABS(fnorm - 5.0_DFP) .LT. tol, "complete matrix")

! Test 2: only the upper triangle is stored
CALL CSRGetFrobeniusNorm(2, .TRUE., [1.0_DFP, 2.0_DFP, 4.0_DFP], [1, 2, 2], &
  [1, 3, 4], fnorm)
CALL OK(ABS(fnorm - 5.0_DFP) .LT. tol, "symmetric matrix")

END PROGRAM main
