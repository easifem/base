!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing IRFFT and IRFFT_ for arrays of rank 1, 2 and 3
!
! The inverse must give back the real data from its half spectrum,
! for even and odd lengths.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: IFFT
USE FFT_Method, ONLY: IRFFT
USE FFT_Method, ONLY: IRFFT_
USE FFT_Method, ONLY: RFFT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 1 round trips, even and odd length
BLOCK
  INTEGER(I4B), PARAMETER :: sizes(4) = [8, 7, 2, 1]
  INTEGER(I4B) :: i, n
  REAL(DFP), ALLOCATABLE :: x(:), y(:)

  DO i = 1, SIZE(sizes)
    n = sizes(i)
    x = TestData(n)
    y = IRFFT(RFFT(x), n)
    CALL OK(IsClose(y, x), "IRFFT undoes RFFT, n = "//Int2Str(n))
  END DO
END BLOCK

! Test 2: the same half spectrum gives two lengths
BLOCK
  COMPLEX(DFPC) :: half(4)
  COMPLEX(DFPC) :: full6(6), full7(7)

  half = [(10.0_DFP, 0.0_DFP), (1.0_DFP, -2.0_DFP), &
          (0.5_DFP, 3.0_DFP), (-1.0_DFP, 0.0_DFP)]

  ! the complete spectrum of length 6 has the conjugates of half(2:3)
  full6 = [half, CONJG(half(3)), CONJG(half(2))]
  CALL OK(IsClose(IRFFT(half, 6), REAL(IFFT(full6), DFP)), &
          "IRFFT with n = 6 matches IFFT")

  ! the complete spectrum of length 7 has the conjugates of half(2:4)
  full7 = [half, CONJG(half(4)), CONJG(half(3)), CONJG(half(2))]
  CALL OK(IsClose(IRFFT(half, 7), REAL(IFFT(full7), DFP)), &
          "IRFFT with n = 7 matches IFFT")
END BLOCK

! Test 3: round trips with each scaling
BLOCK
  INTEGER(I4B), PARAMETER :: n = 12
  REAL(DFP) :: x(n)

  x = TestData(n)
  CALL OK(IsClose(IRFFT(RFFT(x, scale=fftOpt%ortho), n, &
                        scale=fftOpt%ortho), x), &
          "IRFFT undoes RFFT, scale ortho")
  CALL OK(IsClose(IRFFT(RFFT(x, scale=fftOpt%forward), n, &
                        scale=fftOpt%forward), x), &
          "IRFFT undoes RFFT, scale forward")
END BLOCK

! Test 4: rank 2 and rank 3 round trips
BLOCK
  REAL(DFP) :: x2(6, 4), y2(6, 4), z2(5, 4)
  REAL(DFP) :: x3(5, 4, 3), y3(5, 4, 3)

  x2 = RESHAPE(TestData(24), [6, 4])
  y2 = IRFFT(RFFT(x2), 6)
  CALL OK(IsClose(RESHAPE(y2, [24]), RESHAPE(x2, [24])), &
          "IRFFT undoes RFFT, rank 2, even rows")

  z2 = RESHAPE(TestData(20), [5, 4])
  CALL OK(IsClose(RESHAPE(IRFFT(RFFT(z2), 5), [20]), RESHAPE(z2, [20])), &
          "IRFFT undoes RFFT, rank 2, odd rows")

  x3 = RESHAPE(TestData(60), [5, 4, 3])
  y3 = IRFFT(RFFT(x3), 5)
  CALL OK(IsClose(RESHAPE(y3, [60]), RESHAPE(x3, [60])), &
          "IRFFT undoes RFFT, rank 3")
END BLOCK

! Test 5: IRFFT_ writes into an array of the caller
BLOCK
  REAL(DFP) :: x1(9), y1(12)
  REAL(DFP) :: x2(6, 4), y2(6, 4)
  REAL(DFP) :: x3(4, 3, 2), y3(4, 3, 2)
  INTEGER(I4B) :: tsize, nrow, ncol, dim1, dim2, dim3

  x1 = TestData(9)
  y1 = -1.0_DFP
  CALL IRFFT_(RFFT(x1), 9, y1, tsize)
  CALL OK(tsize .EQ. 9, "IRFFT_ returns tsize = n")
  CALL OK(IsClose(y1(1:tsize), x1), "IRFFT_ undoes RFFT, rank 1")
  CALL OK(ALL(y1(10:) .EQ. -1.0_DFP), "IRFFT_ writes only ans(1:tsize)")

  x2 = RESHAPE(TestData(24), [6, 4])
  CALL IRFFT_(RFFT(x2), 6, y2, nrow, ncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 4, "IRFFT_ returns nrow and ncol")
  CALL OK(IsClose(RESHAPE(y2, [24]), RESHAPE(x2, [24])), &
          "IRFFT_ undoes RFFT, rank 2")

  x3 = RESHAPE(TestData(24), [4, 3, 2])
  CALL IRFFT_(RFFT(x3), 4, y3, dim1, dim2, dim3)
  CALL OK(dim1 .EQ. 4 .AND. dim2 .EQ. 3 .AND. dim3 .EQ. 2, &
          "IRFFT_ returns dim1, dim2 and dim3")
  CALL OK(IsClose(RESHAPE(y3, [24]), RESHAPE(x3, [24])), &
          "IRFFT_ undoes RFFT, rank 3")
END BLOCK

CONTAINS

! Returns n real numbers without symmetry.
FUNCTION TestData(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n)
  INTEGER(I4B) :: j

  DO j = 1, n
    ans(j) = SIN(1.3_DFP * j) + 0.1_DFP * j
  END DO
END FUNCTION TestData

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans
  REAL(DFP) :: tol

  tol = 1.0E+3_DFP * EPSILON(1.0_DFP) * MAX(1.0_DFP, MAXVAL(ABS(b)))
  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. tol
END FUNCTION IsClose

! Converts an integer to a string.
FUNCTION Int2Str(i) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(20) :: buf

  WRITE (buf, '(I0)') i
  ans = TRIM(buf)
END FUNCTION Int2Str

END PROGRAM main
