!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing RFFT and RFFT_ for real arrays of rank 1, 2 and 3
!
! The half spectrum must equal the first n/2 + 1 rows of the complex
! transform of the same data.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: FFT
USE FFT_Method, ONLY: RFFT
USE FFT_Method, ONLY: RFFT_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 1, even and odd length
BLOCK
  INTEGER(I4B), PARAMETER :: sizes(3) = [8, 7, 1]
  INTEGER(I4B) :: i, n
  REAL(DFP), ALLOCATABLE :: x(:)
  COMPLEX(DFPC), ALLOCATABLE :: full(:), half(:)

  DO i = 1, SIZE(sizes)
    n = sizes(i)
    x = TestData(n)
    full = FFT(CMPLX(x, 0.0_DFP, KIND=DFPC))
    half = RFFT(x)
    CALL OK(SIZE(half) .EQ. n / 2 + 1, &
            "size of RFFT is n/2 + 1, n = "//Int2Str(n))
    CALL OK(IsClose(half, full(1:n / 2 + 1)), &
            "RFFT matches FFT, n = "//Int2Str(n))
  END DO
END BLOCK

! Test 2: a cosine has one peak of height n/2
BLOCK
  INTEGER(I4B), PARAMETER :: n = 16, k = 3
  REAL(DFP) :: x(n)
  COMPLEX(DFPC) :: exact(n / 2 + 1)
  INTEGER(I4B) :: j

  DO j = 0, n - 1
    x(j + 1) = COS(2.0_DFP * Pi * k * j / n)
  END DO
  exact = (0.0_DFP, 0.0_DFP)
  exact(k + 1) = CMPLX(n / 2, 0, DFPC)
  CALL OK(IsClose(RFFT(x), exact), "RFFT of a cosine")
  CALL OK(IsClose(RFFT(x, scale=fftOpt%forward), exact / REAL(n, DFP)), &
          "RFFT of a cosine with scale forward")
END BLOCK

! Test 3: rank 2 and rank 3, only the first dimension is halved
BLOCK
  REAL(DFP) :: x2(6, 4), x3(5, 4, 3)
  COMPLEX(DFPC) :: full2(6, 4), half2(4, 4)
  COMPLEX(DFPC) :: full3(5, 4, 3), half3(3, 4, 3)

  x2 = RESHAPE(TestData(24), [6, 4])
  full2 = FFT(CMPLX(x2, 0.0_DFP, KIND=DFPC))
  half2 = RFFT(x2)
  CALL OK(IsClose(RESHAPE(half2, [16]), RESHAPE(full2(1:4, :), [16])), &
          "RFFT matches FFT, rank 2")

  x3 = RESHAPE(TestData(60), [5, 4, 3])
  full3 = FFT(CMPLX(x3, 0.0_DFP, KIND=DFPC))
  half3 = RFFT(x3)
  CALL OK(IsClose(RESHAPE(half3, [36]), RESHAPE(full3(1:3, :, :), [36])), &
          "RFFT matches FFT, rank 3")
END BLOCK

! Test 4: RFFT_ writes into an array of the caller
BLOCK
  REAL(DFP) :: x1(10), x2(6, 4), x3(5, 4, 3)
  COMPLEX(DFPC) :: half1(8), half2(4, 4), half3(3, 4, 3)
  INTEGER(I4B) :: tsize, nrow, ncol, dim1, dim2, dim3

  x1 = TestData(10)
  half1 = (-1.0_DFP, -1.0_DFP)
  CALL RFFT_(x1, half1, tsize)
  CALL OK(tsize .EQ. 6, "RFFT_ returns tsize = n/2+1")
  CALL OK(IsClose(half1(1:tsize), RFFT(x1)), "RFFT_ matches RFFT, rank 1")
  CALL OK(ALL(half1(7:) .EQ. (-1.0_DFP, -1.0_DFP)), &
          "RFFT_ writes only ans(1:tsize)")

  x2 = RESHAPE(TestData(24), [6, 4])
  CALL RFFT_(x2, half2, nrow, ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "RFFT_ returns nrow and ncol")
  CALL OK(IsClose(RESHAPE(half2, [16]), RESHAPE(RFFT(x2), [16])), &
          "RFFT_ matches RFFT, rank 2")

  x3 = RESHAPE(TestData(60), [5, 4, 3])
  CALL RFFT_(x3, half3, dim1, dim2, dim3, scale=fftOpt%ortho)
  CALL OK(dim1 .EQ. 3 .AND. dim2 .EQ. 4 .AND. dim3 .EQ. 3, &
          "RFFT_ returns dim1, dim2 and dim3")
  CALL OK(IsClose(RESHAPE(half3, [36]), &
                  RESHAPE(RFFT(x3), [36]) / SQRT(60.0_DFP)), &
          "RFFT_ with scale ortho, rank 3")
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
  COMPLEX(DFPC), INTENT(IN) :: a(:), b(:)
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
