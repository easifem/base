!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Contraction when the contracted extents differ

PROGRAM main
USE ContractionUtility, ONLY: Contraction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: one = 1.0_DFP
INTEGER(I4B) :: ii

! b1 to b4 have extent 3 in each dimension, s1 to s4 have extent 2
! All entries of s1 to s4 are 1, so a contraction with them is a sum
REAL(DFP) :: b1(3), b2(3, 3), b3(3, 3, 3), b4(3, 3, 3, 3)
REAL(DFP) :: s1(2), s2(2, 2), s3(2, 2, 2), s4(2, 2, 2, 2)

b1 = [(REAL(ii, DFP), ii=1, 3)]
b2 = RESHAPE([(REAL(ii, DFP), ii=1, 9)], SHAPE(b2))
b3 = RESHAPE([(REAL(ii, DFP), ii=1, 27)], SHAPE(b3))
b4 = RESHAPE([(REAL(ii, DFP), ii=1, 81)], SHAPE(b4))
s1 = one
s2 = one
s3 = one
s4 = one

! Test 1: both arrays have the same rank
BLOCK
  REAL(DFP) :: m1(3, 2), m2(2, 3), ans

  ans = SUM(b1(1:2))
  CALL OK(ABS(Contraction(b1, s1) - ans) .LT. tol, "r1 r1")
  CALL OK(ABS(Contraction(s1, b1) - ans) .LT. tol, "r1 r1, swapped")

  ans = SUM(b2(1:2, 1:2))
  CALL OK(ABS(Contraction(b2, s2) - ans) .LT. tol, "r2 r2")
  CALL OK(ABS(Contraction(s2, b2) - ans) .LT. tol, "r2 r2, swapped")

  m1 = b2(:, 1:2)
  m2 = one
  CALL OK(ABS(Contraction(m1, m2) - ans) .LT. tol, "r2 r2, mixed")

  ans = SUM(b3(1:2, 1:2, 1:2))
  CALL OK(ABS(Contraction(b3, s3) - ans) .LT. tol, "r3 r3")
  CALL OK(ABS(Contraction(s3, b3) - ans) .LT. tol, "r3 r3, swapped")

  ans = SUM(b4(1:2, 1:2, 1:2, 1:2))
  CALL OK(ABS(Contraction(b4, s4) - ans) .LT. tol, "r4 r4")
  CALL OK(ABS(Contraction(s4, b4) - ans) .LT. tol, "r4 r4, swapped")
END BLOCK

! Test 2: the second array has the lower rank and is smaller
BLOCK
  REAL(DFP) :: v(3), m(3, 3)

  v = SUM(b2(:, 1:2), 2)
  CALL OK(ALL(ABS(Contraction(b2, s1) - v) .LT. tol), "r2 r1")

  v = SUM(SUM(b3(:, 1:2, 1:2), 3), 2)
  CALL OK(ALL(ABS(Contraction(b3, s2) - v) .LT. tol), "r3 r2")

  m = SUM(SUM(b4(:, :, 1:2, 1:2), 4), 3)
  CALL OK(ALL(ABS(Contraction(b4, s2) - m) .LT. tol), "r4 r2")

  v = SUM(SUM(SUM(b4(:, 1:2, 1:2, 1:2), 4), 3), 2)
  CALL OK(ALL(ABS(Contraction(b4, s3) - v) .LT. tol), "r4 r3")
END BLOCK

! Test 3: the second array has the lower rank and is larger
BLOCK
  REAL(DFP) :: ans

  ans = SUM(b1(1:2))
  CALL OK(ALL(ABS(Contraction(s2, b1) - ans) .LT. tol), "r2 r1, larger")

  ans = SUM(b2(1:2, 1:2))
  CALL OK(ALL(ABS(Contraction(s3, b2) - ans) .LT. tol), "r3 r2, larger")
  CALL OK(ALL(ABS(Contraction(s4, b2) - ans) .LT. tol), "r4 r2, larger")

  ans = SUM(b3(1:2, 1:2, 1:2))
  CALL OK(ALL(ABS(Contraction(s4, b3) - ans) .LT. tol), "r4 r3, larger")
END BLOCK

! Test 4: the first array has the lower rank and is smaller
BLOCK
  REAL(DFP) :: v(3), m(3, 3)

  v = SUM(b2(1:2, :), 1)
  CALL OK(ALL(ABS(Contraction(s1, b2) - v) .LT. tol), "r1 r2")

  v = SUM(SUM(b3(1:2, 1:2, :), 1), 1)
  CALL OK(ALL(ABS(Contraction(s2, b3) - v) .LT. tol), "r2 r3")

  m = SUM(SUM(b4(1:2, 1:2, :, :), 1), 1)
  CALL OK(ALL(ABS(Contraction(s2, b4) - m) .LT. tol), "r2 r4")

  v = SUM(SUM(SUM(b4(1:2, 1:2, 1:2, :), 1), 1), 1)
  CALL OK(ALL(ABS(Contraction(s3, b4) - v) .LT. tol), "r3 r4")
END BLOCK

! Test 5: the first array has the lower rank and is larger
BLOCK
  REAL(DFP) :: ans

  ans = SUM(b1(1:2))
  CALL OK(ALL(ABS(Contraction(b1, s2) - ans) .LT. tol), "r1 r2, larger")

  ans = SUM(b2(1:2, 1:2))
  CALL OK(ALL(ABS(Contraction(b2, s3) - ans) .LT. tol), "r2 r3, larger")
  CALL OK(ALL(ABS(Contraction(b2, s4) - ans) .LT. tol), "r2 r4, larger")

  ans = SUM(b3(1:2, 1:2, 1:2))
  CALL OK(ALL(ABS(Contraction(b3, s4) - ans) .LT. tol), "r3 r4, larger")
END BLOCK
END PROGRAM main
