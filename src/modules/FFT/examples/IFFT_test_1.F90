!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing IFFT and IFFT_ for complex arrays of rank 1, 2 and 3
!
! An inverse transform must undo the forward transform with the same
! scaling.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: FFT
USE FFT_Method, ONLY: IFFT
USE FFT_Method, ONLY: IFFT_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: IFFT undoes FFT for each scaling, rank 1
BLOCK
  INTEGER(I4B), PARAMETER :: n = 9
  INTEGER(I4B) :: i
  COMPLEX(DFPC) :: x(n)
  INTEGER(I4B) :: opts(3)
  CHARACTER(8) :: names(3)

  opts = [fftOpt%backward, fftOpt%ortho, fftOpt%forward]
  names = ["backward", "ortho   ", "forward "]
  x = TestData(n)

  DO i = 1, 3
    CALL OK(IsClose(IFFT(FFT(x, scale=opts(i)), scale=opts(i)), x), &
            "IFFT undoes FFT, rank 1, scale "//TRIM(names(i)))
  END DO

  CALL OK(IsClose(IFFT(FFT(x)), x), "IFFT undoes FFT, default scale")
END BLOCK

! Test 2: IFFT matches the plain inverse transform
BLOCK
  INTEGER(I4B), PARAMETER :: n = 6
  COMPLEX(DFPC) :: x(n)

  x = TestData(n)
  CALL OK(IsClose(IFFT(x), NaiveInverse(x) / REAL(n, DFP)), &
          "IFFT matches the plain inverse DFT, scaled by 1/n")
  CALL OK(IsClose(IFFT(x, scale=fftOpt%forward), NaiveInverse(x)), &
          "IFFT with scale forward is not scaled")
END BLOCK

! Test 3: scale ortho keeps the energy of the data
BLOCK
  INTEGER(I4B), PARAMETER :: n = 16
  COMPLEX(DFPC) :: x(n), y(n)
  REAL(DFP) :: ex, ey

  x = TestData(n)
  y = FFT(x, scale=fftOpt%ortho)
  ex = SUM(ABS(x)**2)
  ey = SUM(ABS(y)**2)
  CALL OK(ABS(ex - ey) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * ex, &
          "FFT with scale ortho keeps the sum of squares")
END BLOCK

! Test 4: IFFT undoes FFT for rank 2 and rank 3
BLOCK
  COMPLEX(DFPC) :: x2(4, 7), y2(4, 7)
  COMPLEX(DFPC) :: x3(3, 4, 5), y3(3, 4, 5)

  x2 = RESHAPE(TestData(28), [4, 7])
  y2 = IFFT(FFT(x2))
  CALL OK(IsClose(RESHAPE(y2, [28]), RESHAPE(x2, [28])), &
          "IFFT undoes FFT, rank 2")

  y2 = IFFT(FFT(x2, scale=fftOpt%ortho), scale=fftOpt%ortho)
  CALL OK(IsClose(RESHAPE(y2, [28]), RESHAPE(x2, [28])), &
          "IFFT undoes FFT, rank 2, scale ortho")

  x3 = RESHAPE(TestData(60), [3, 4, 5])
  y3 = IFFT(FFT(x3))
  CALL OK(IsClose(RESHAPE(y3, [60]), RESHAPE(x3, [60])), &
          "IFFT undoes FFT, rank 3")
END BLOCK

! Test 5: IFFT_ writes into an array of the caller
BLOCK
  COMPLEX(DFPC) :: x1(8), y1(8)
  COMPLEX(DFPC) :: x2(4, 6), y2(4, 6)
  COMPLEX(DFPC) :: x3(2, 3, 4), y3(2, 3, 4)
  INTEGER(I4B) :: tsize, nrow, ncol, dim1, dim2, dim3

  x1 = TestData(8)
  CALL IFFT_(FFT(x1), y1, tsize)
  CALL OK(tsize .EQ. 8, "IFFT_ returns tsize")
  CALL OK(IsClose(y1, x1), "IFFT_ undoes FFT, rank 1")

  x2 = RESHAPE(TestData(24), [4, 6])
  CALL IFFT_(FFT(x2), y2, nrow, ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 6, "IFFT_ returns nrow and ncol")
  CALL OK(IsClose(RESHAPE(y2, [24]), RESHAPE(x2, [24])), &
          "IFFT_ undoes FFT, rank 2")

  x3 = RESHAPE(TestData(24), [2, 3, 4])
  CALL IFFT_(FFT(x3), y3, dim1, dim2, dim3)
  CALL OK(dim1 .EQ. 2 .AND. dim2 .EQ. 3 .AND. dim3 .EQ. 4, &
          "IFFT_ returns dim1, dim2 and dim3")
  CALL OK(IsClose(RESHAPE(y3, [24]), RESHAPE(x3, [24])), &
          "IFFT_ undoes FFT, rank 3")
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

! Plain inverse discrete Fourier transform, without scaling.
FUNCTION NaiveInverse(x) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: x(:)
  COMPLEX(DFPC) :: ans(SIZE(x))
  INTEGER(I4B) :: j, k, n
  REAL(DFP) :: arg

  n = SIZE(x)
  DO j = 0, n - 1
    ans(j + 1) = (0.0_DFP, 0.0_DFP)
    DO k = 0, n - 1
      arg = 2.0_DFP * Pi * REAL(MOD(j * k, n), DFP) / REAL(n, DFP)
      ans(j + 1) = ans(j + 1) + x(k + 1) * CMPLX(COS(arg), SIN(arg), DFPC)
    END DO
  END DO
END FUNCTION NaiveInverse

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
