!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ExpMesh is accurate for a close to 1 and for a very large a

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GridPointUtility, ONLY: ExpMesh
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(n + 1), s(n + 1)
INTEGER(I4B) :: ii

! Nodes of the uniform mesh on [0, 1]
s = [(REAL(ii - 1, DFP) / n, ii=1, n + 1)]

! Test 1: a = 1 + EPSILON gives an almost uniform mesh
BLOCK
  x = ExpMesh(rmin=0.0_DFP, rmax=1.0_DFP, a=1.0_DFP + EPSILON(1.0_DFP), &
              N=n)
  CALL OK(ALL(x(2:n + 1) .GT. x(1:n)), "1 + eps: nodes increase")
  CALL OK(MAXVAL(ABS(x - s)) .LT. tol, "1 + eps: almost uniform")

  x = ExpMesh(rmin=0.0_DFP, rmax=1.0_DFP, a=1.0_DFP - EPSILON(1.0_DFP), &
              N=n)
  CALL OK(ALL(x(2:n + 1) .GT. x(1:n)), "1 - eps: nodes increase")
  CALL OK(MAXVAL(ABS(x - s)) .LT. tol, "1 - eps: almost uniform")
END BLOCK

! Test 2: to first order in b = LOG(a) * N / (N - 1), the nodes are
! s + b * s * (s - 1) / 2
BLOCK
  REAL(DFP) :: a, b
  a = 1.0_DFP + 1.0E-8_DFP
  b = LOG(a) * n / (n - 1)
  x = ExpMesh(rmin=0.0_DFP, rmax=1.0_DFP, a=a, N=n)
  CALL OK(MAXVAL(ABS(x - s - 0.5_DFP * b * s * (s - 1.0_DFP))) .LT. tol, &
          "a = 1 + 1.0E-8: nodes")
END BLOCK

! Test 3: the same as test 1 in REAL32
BLOCK
  REAL(REAL32) :: y(n + 1)
  y = ExpMesh(rmin=0.0_REAL32, rmax=1.0_REAL32, &
              a=1.0_REAL32 + EPSILON(1.0_REAL32), N=n)
  CALL OK(ALL(y(2:n + 1) .GT. y(1:n)), "REAL32, 1 + eps: nodes increase")
  CALL OK(MAXVAL(ABS(y - s)) .LT. 1.0E-5_DFP, &
          "REAL32, 1 + eps: almost uniform")
END BLOCK

! Test 4: a very large a does not overflow
BLOCK
  REAL(DFP) :: z(3)
  z = ExpMesh(rmin=0.0_DFP, rmax=1.0_DFP, a=1.0E+200_DFP, N=2_I4B)
  CALL OK(ABS(z(1)) .LT. tol, "large a: first node")
  CALL OK(ABS(z(3) - 1.0_DFP) .LT. tol, "large a: last node")
END BLOCK

END PROGRAM main
