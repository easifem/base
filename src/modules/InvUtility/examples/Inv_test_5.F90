!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: INV of regular matrices with a small determinant

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InvUtility, ONLY: INV
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-3_DFP
REAL(DFP), PARAMETER :: small = 1.0E-6_DFP

! Test 1: small multiples of the identity, sizes 1 to 6
BLOCK
  REAL(DFP) :: a(6, 6), b(6, 6)
  INTEGER(I4B) :: n
  CHARACTER(1) :: label

  DO n = 1, 6
    WRITE (label, "(I1)") n
    a = small * Eye(6_I4B)
    b = 0.0_DFP
    CALL INV(invA=b(1:n, 1:n), A=a(1:n, 1:n))
    CALL OK(ALL(ABS(small * b(1:n, 1:n) - Eye(n)) .LT. tol), &
            "small multiple of the identity, n = "//label)
  END DO
END BLOCK

! Test 2: small full matrix, the order of the entries is kept
BLOCK
  REAL(DFP) :: a(3, 3), b(3, 3)

  a = small * RESHAPE([2.0_DFP, 1.0_DFP, 0.5_DFP, &
                       -1.0_DFP, 3.0_DFP, 0.25_DFP, &
                       0.0_DFP, 1.5_DFP, 4.0_DFP], [3, 3])
  CALL INV(invA=b, A=a)
  CALL OK(IsInverse(a, b), "small 3 x 3 matrix")
END BLOCK

! Test 3: Jacobian of a thin element, small rows or small columns
BLOCK
  REAL(DFP) :: a(2, 2), b(2, 2)

  a(1, :) = [1.0_DFP, 1.0_DFP]
  a(2, :) = [1.0E-20_DFP, -1.0E-20_DFP]
  CALL INV(invA=b, A=a)
  CALL OK(IsInverse(a, b), "small row")

  a = TRANSPOSE(a)
  CALL INV(invA=b, A=a)
  CALL OK(IsInverse(a, b), "small column")
END BLOCK

! Test 4: singular matrices give zero at any scale
BLOCK
  REAL(DFP) :: a(3, 3), b(3, 3)

  a = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, &
               4.0_DFP, 5.0_DFP, 6.0_DFP, &
               7.0_DFP, 8.0_DFP, 9.0_DFP], [3, 3])

  b = 1.0_DFP
  CALL INV(invA=b, A=SCALE(a, -20))
  CALL OK(ALL(b .EQ. 0.0_DFP), "singular matrix, small entries")

  b = 1.0_DFP
  CALL INV(invA=b, A=SCALE(a, 20))
  CALL OK(ALL(b .EQ. 0.0_DFP), "singular matrix, large entries")

  a(:, 2) = 0.0_DFP
  b = 1.0_DFP
  CALL INV(invA=b, A=a)
  CALL OK(ALL(b .EQ. 0.0_DFP), "matrix with a zero column")

  a = TRANSPOSE(a)
  b = 1.0_DFP
  CALL INV(invA=b, A=a)
  CALL OK(ALL(b .EQ. 0.0_DFP), "matrix with a zero row")
END BLOCK

CONTAINS

PURE FUNCTION Eye(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! size of the matrix
  REAL(DFP) :: ans(n, n)
  !! identity matrix
  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, n
    ans(ii, ii) = 1.0_DFP
  END DO
END FUNCTION Eye

PURE FUNCTION IsInverse(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :)
  !! matrix
  REAL(DFP), INTENT(IN) :: b(:, :)
  !! inverse of a
  LOGICAL :: ans
  !! true if MATMUL(a, b) is the identity

  ans = ALL(ABS(MATMUL(a, b) - Eye(SIZE(a, 1, kind=I4B))) .LT. tol)
END FUNCTION IsInverse

END PROGRAM main
