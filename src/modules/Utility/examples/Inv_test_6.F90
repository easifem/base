!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: INV writes only the leading block of an invA larger than A

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InvUtility, ONLY: INV
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxSize = 6
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pad = -7.0_DFP
REAL(DFP) :: a(maxSize, maxSize), b(maxSize + 1, maxSize + 2)
REAL(DFP) :: expected(maxSize + 1, maxSize + 2)
CHARACTER(6) :: label
INTEGER(I4B) :: n, ii

DO n = 1, maxSize
  WRITE (label, "(A, I0)") "size ", n

  ! Test 1: a regular matrix, 2 on the diagonal and 1 above it
  BLOCK
    a = 0.0_DFP
    DO ii = 1, n
      a(ii, ii) = 2.0_DFP
      IF (ii .LT. n) a(ii, ii + 1) = 1.0_DFP
    END DO

    b = pad
    CALL INV(invA=b, A=a(1:n, 1:n))

    ! The product of A and the leading block of invA is the identity
    expected = pad
    expected(1:n, 1:n) = 0.0_DFP
    DO ii = 1, n
      expected(ii, ii) = 1.0_DFP
    END DO
    b(1:n, 1:n) = MATMUL(a(1:n, 1:n), b(1:n, 1:n))
    CALL OK(MAXVAL(ABS(b - expected)) .LT. tol, label//": regular")
  END BLOCK

  ! Test 2: a singular matrix, its last row is zero
  BLOCK
    a(n, :) = 0.0_DFP
    b = pad
    CALL INV(invA=b, A=a(1:n, 1:n))

    expected = pad
    expected(1:n, 1:n) = 0.0_DFP
    CALL OK(MAXVAL(ABS(b - expected)) .LT. tol, label//": zero row")
  END BLOCK

  ! Test 3: a singular matrix of ones
  IF (n .GT. 1) THEN
    a = 1.0_DFP
    b = pad
    CALL INV(invA=b, A=a(1:n, 1:n))
    CALL OK(MAXVAL(ABS(b - expected)) .LT. tol, label//": ones")
  END IF
END DO

END PROGRAM main
