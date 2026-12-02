!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing SOFTEQ and SOFTEQR with a user defined tolerance

PROGRAM main
USE ApproxUtility, ONLY: SOFTEQ
USE ApproxUtility, ONLY: SOFTEQR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! All values below are exact in binary, so the bounds are exact too.

! Test 1: SOFTEQ uses the tolerance as an absolute bound
BLOCK
  REAL(DFP) :: a, b, tol
  a = 1.0_DFP
  tol = 0.5_DFP
  b = 1.25_DFP
  CALL OK(SOFTEQ(a, b, tol), "SOFTEQ: inside tolerance")
  b = 1.5_DFP
  CALL OK(SOFTEQ(a, b, tol), "SOFTEQ: on the tolerance")
  CALL OK(SOFTEQ(b, a, tol), "SOFTEQ: on the tolerance swapped")
  b = 1.75_DFP
  CALL OK(.NOT. SOFTEQ(a, b, tol), "SOFTEQ: outside tolerance")
END BLOCK

! Test 2: SOFTEQ with zero tolerance
BLOCK
  REAL(DFP) :: a, b
  a = 3.0_DFP
  b = NEAREST(a, 4.0_DFP)
  CALL OK(SOFTEQ(a, a, 0.0_DFP), "SOFTEQ: zero tolerance, equal")
  CALL OK(.NOT. SOFTEQ(a, b, 0.0_DFP), "SOFTEQ: zero tolerance, adjacent")
END BLOCK

! Test 3: SOFTEQ is elemental
BLOCK
  REAL(DFP) :: a(2), b(2)
  LOGICAL(LGT) :: ans(2)
  a = [1.0_DFP, 2.0_DFP]
  b = [1.25_DFP, 4.0_DFP]
  ans = SOFTEQ(a, b, 0.5_DFP)
  CALL OK(ans(1) .AND. .NOT. ans(2), "SOFTEQ: elemental on arrays")
END BLOCK

! Test 4: SOFTEQR scales the tolerance with the larger magnitude
BLOCK
  REAL(DFP) :: a, b, tol
  tol = 0.25_DFP
  a = 4.0_DFP
  b = 3.0_DFP
  CALL OK(SOFTEQR(a, b, tol), "SOFTEQR: on the scaled tolerance")
  CALL OK(SOFTEQR(b, a, tol), "SOFTEQR: on the tolerance swapped")
  b = 2.5_DFP
  CALL OK(.NOT. SOFTEQR(a, b, tol), "SOFTEQR: outside tolerance")
  a = -4.0_DFP
  b = -3.0_DFP
  CALL OK(SOFTEQR(a, b, tol), "SOFTEQR: negative values")
  a = 4096.0_DFP
  b = 4000.0_DFP
  CALL OK(SOFTEQR(a, b, tol), "SOFTEQR: large values")
END BLOCK

! Test 5: SOFTEQR around zero
BLOCK
  REAL(DFP) :: a, b
  a = 0.0_DFP
  b = 1.0_DFP
  CALL OK(SOFTEQR(a, a, 0.5_DFP), "SOFTEQR: both values zero")
  CALL OK(.NOT. SOFTEQR(a, b, 0.5_DFP), "SOFTEQR: zero and one")
END BLOCK

END PROGRAM main
