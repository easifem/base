!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing FFT and FFT_ for complex arrays of rank 2 and 3
!
! The shapes are not square, so a wrong order of the dimensions fails.
! The results are compared with plain transforms along each dimension.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: FFT
USE FFT_Method, ONLY: FFT_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a plane wave has one nonzero entry at its frequency
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 4, n2 = 6, k1 = 1, k2 = 2
  COMPLEX(DFPC) :: x(n1, n2), ans(n1, n2), exact(n1, n2)
  INTEGER(I4B) :: j1, j2
  REAL(DFP) :: arg

  DO j2 = 0, n2 - 1
    DO j1 = 0, n1 - 1
      arg = 2.0_DFP * Pi * (REAL(k1 * j1, DFP) / n1 + &
                            REAL(k2 * j2, DFP) / n2)
      x(j1 + 1, j2 + 1) = CMPLX(COS(arg), SIN(arg), DFPC)
    END DO
  END DO

  exact = (0.0_DFP, 0.0_DFP)
  exact(k1 + 1, k2 + 1) = CMPLX(n1 * n2, 0, DFPC)
  ans = FFT(x)
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2]), RESHAPE(exact, [n1 * n2])), &
          "FFT of a plane wave of rank 2")
END BLOCK

! Test 2: rank 2, compared with plain transforms along each dimension
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 5, n2 = 8
  COMPLEX(DFPC) :: x(n1, n2), ans(n1, n2), exact(n1, n2)
  COMPLEX(DFPC) :: big(n1 + 2, n2 + 1)
  INTEGER(I4B) :: j, nrow, ncol

  x = RESHAPE(TestData(n1 * n2), [n1, n2])
  exact = x
  DO j = 1, n2
    exact(:, j) = NaiveDFT(exact(:, j))
  END DO
  DO j = 1, n1
    exact(j, :) = NaiveDFT(exact(j, :))
  END DO

  ans = FFT(x)
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2]), RESHAPE(exact, [n1 * n2])), &
          "FFT of rank 2 matches the plain DFT")

  ans = (0.0_DFP, 0.0_DFP)
  CALL FFT_(x, ans, nrow, ncol)
  CALL OK(nrow .EQ. n1 .AND. ncol .EQ. n2, "FFT_ returns nrow and ncol")
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2]), RESHAPE(exact, [n1 * n2])), &
          "FFT_ of rank 2 matches the plain DFT")

  big = (-1.0_DFP, -1.0_DFP)
  CALL FFT_(x, big, nrow, ncol)
  CALL OK(IsClose(RESHAPE(big(1:nrow, 1:ncol), [n1 * n2]), &
                  RESHAPE(exact, [n1 * n2])), &
          "FFT_ of rank 2 into a larger ans")
  CALL OK(ALL(big(n1 + 1:, :) .EQ. (-1.0_DFP, -1.0_DFP)) .AND. &
          ALL(big(:, n2 + 1:) .EQ. (-1.0_DFP, -1.0_DFP)), &
          "FFT_ of rank 2 writes only ans(1:nrow, 1:ncol)")

  ans = FFT(x, scale=fftOpt%forward)
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2]), &
                  RESHAPE(exact, [n1 * n2]) / REAL(n1 * n2, DFP)), &
          "FFT of rank 2 with scale forward")
END BLOCK

! Test 3: rank 3, compared with plain transforms along each dimension
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 3, n2 = 4, n3 = 5
  COMPLEX(DFPC) :: x(n1, n2, n3), ans(n1, n2, n3), exact(n1, n2, n3)
  INTEGER(I4B) :: i, j, dim1, dim2, dim3

  x = RESHAPE(TestData(n1 * n2 * n3), [n1, n2, n3])
  exact = x
  DO j = 1, n3
    DO i = 1, n2
      exact(:, i, j) = NaiveDFT(exact(:, i, j))
    END DO
  END DO
  DO j = 1, n3
    DO i = 1, n1
      exact(i, :, j) = NaiveDFT(exact(i, :, j))
    END DO
  END DO
  DO j = 1, n2
    DO i = 1, n1
      exact(i, j, :) = NaiveDFT(exact(i, j, :))
    END DO
  END DO

  ans = FFT(x)
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2 * n3]), &
                  RESHAPE(exact, [n1 * n2 * n3])), &
          "FFT of rank 3 matches the plain DFT")

  ans = (0.0_DFP, 0.0_DFP)
  CALL FFT_(x, ans, dim1, dim2, dim3)
  CALL OK(dim1 .EQ. n1 .AND. dim2 .EQ. n2 .AND. dim3 .EQ. n3, &
          "FFT_ returns dim1, dim2 and dim3")
  CALL OK(IsClose(RESHAPE(ans, [n1 * n2 * n3]), &
                  RESHAPE(exact, [n1 * n2 * n3])), &
          "FFT_ of rank 3 matches the plain DFT")
END BLOCK

CONTAINS

! Returns n complex numbers that are not symmetric.
FUNCTION TestData(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  COMPLEX(DFPC) :: ans(n)
  INTEGER(I4B) :: j

  DO j = 1, n
    ans(j) = CMPLX(SIN(1.3_DFP * j) + 0.1_DFP * j, &
                   COS(0.7_DFP * j * j), KIND=DFPC)
  END DO
END FUNCTION TestData

! Plain discrete Fourier transform, without scaling.
FUNCTION NaiveDFT(x) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: x(:)
  COMPLEX(DFPC) :: ans(SIZE(x))
  INTEGER(I4B) :: j, k, n
  REAL(DFP) :: arg

  n = SIZE(x)
  DO k = 0, n - 1
    ans(k + 1) = (0.0_DFP, 0.0_DFP)
    DO j = 0, n - 1
      arg = -2.0_DFP * Pi * REAL(MOD(j * k, n), DFP) / REAL(n, DFP)
      ans(k + 1) = ans(k + 1) + x(j + 1) * CMPLX(COS(arg), SIN(arg), DFPC)
    END DO
  END DO
END FUNCTION NaiveDFT

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans
  REAL(DFP) :: tol

  tol = 1.0E+3_DFP * EPSILON(1.0_DFP) * MAX(1.0_DFP, MAXVAL(ABS(b)))
  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. tol
END FUNCTION IsClose

END PROGRAM main
