!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing the absolute term in the tolerance of SOFTEQR

PROGRAM main
USE ApproxUtility, ONLY: SOFTEQR
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: REAL64, numbers close to zero are equal
BLOCK
  REAL(REAL64) :: a, b, tol
  a = 0.0_REAL64
  b = 1.0E-16_REAL64
  tol = 1.0E-3_REAL64
  CALL OK(SOFTEQR(a, b, tol), "SOFTEQR: zero and 1.0E-16")
  b = 1.0E-10_REAL64
  CALL OK(.NOT. SOFTEQR(a, b, tol), "SOFTEQR: zero and 1.0E-10")
END BLOCK

! Test 2: REAL32, numbers close to zero are equal
BLOCK
  REAL(REAL32) :: a, b, tol
  a = 0.0_REAL32
  b = 1.0E-8_REAL32
  tol = 1.0E-3_REAL32
  CALL OK(SOFTEQR(a, b, tol), "SOFTEQR: REAL32, zero and 1.0E-8")
  b = 1.0E-4_REAL32
  CALL OK(.NOT. SOFTEQR(a, b, tol), "SOFTEQR: REAL32, zero and 1.0E-4")
END BLOCK

END PROGRAM main
