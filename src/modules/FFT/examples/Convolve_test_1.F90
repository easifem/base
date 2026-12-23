!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing Convolve against a direct sum

PROGRAM main
USE FFT_Method, ONLY: Convolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: product of the polynomials 1 + x and 1 - x
BLOCK
  CALL OK(IsClose(Convolve([1.0_DFP, 1.0_DFP], [1.0_DFP, -1.0_DFP]), &
                  [1.0_DFP, 0.0_DFP, -1.0_DFP]), &
          "Convolve gives (1 + x)(1 - x) = 1 - x**2")
END BLOCK

! Test 2: vectors of different sizes, compared with a direct sum
BLOCK
  REAL(DFP) :: a(7), b(4)
  INTEGER(I4B) :: j

  a = [(SIN(1.1_DFP * j), j=1, 7)]
  b = [(COS(0.3_DFP * j * j), j=1, 4)]
  CALL OK(SIZE(Convolve(a, b)) .EQ. 10, "size of Convolve is 7 + 4 - 1")
  CALL OK(IsClose(Convolve(a, b), DirectConvolve(a, b)), &
          "Convolve matches the direct sum")
  CALL OK(IsClose(Convolve(b, a), DirectConvolve(a, b)), &
          "Convolve does not depend on the order")
END BLOCK

! Test 3: a vector of size 1 scales the other vector
BLOCK
  REAL(DFP) :: b(5)

  b = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, 4.0_DFP]
  CALL OK(IsClose(Convolve([2.0_DFP], b), 2.0_DFP * b), &
          "Convolve with a vector of size 1")
END BLOCK

CONTAINS

! Direct linear convolution.
FUNCTION DirectConvolve(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  REAL(DFP) :: ans(SIZE(a) + SIZE(b) - 1)
  INTEGER(I4B) :: i, j

  ans = 0.0_DFP
  DO j = 1, SIZE(b)
    DO i = 1, SIZE(a)
      ans(i + j - 1) = ans(i + j - 1) + a(i) * b(j)
    END DO
  END DO
END FUNCTION DirectConvolve

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsClose

END PROGRAM main
