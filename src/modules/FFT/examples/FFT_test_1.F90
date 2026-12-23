!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing FFT and FFT_ for complex vectors
!
! The results are compared with a plain discrete Fourier transform,
! which takes n**2 operations.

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

! Test 1: vectors of even, odd and prime length
BLOCK
  INTEGER(I4B) :: n, i
  INTEGER(I4B), PARAMETER :: sizes(4) = [8, 7, 13, 64]
  COMPLEX(DFPC), ALLOCATABLE :: x(:), ans(:), exact(:)

  DO i = 1, SIZE(sizes)
    n = sizes(i)
    x = TestData(n)
    exact = NaiveDFT(x)
    ans = FFT(x)
    CALL OK(IsClose(ans, exact), "FFT matches the plain DFT, n = "// &
            Int2Str(n))
  END DO
END BLOCK

! Test 2: transforms with known values
BLOCK
  COMPLEX(DFPC) :: x(4), ans(4)

  ! a pulse at the first entry has a flat spectrum
  x = (0.0_DFP, 0.0_DFP)
  x(1) = (1.0_DFP, 0.0_DFP)
  ans = FFT(x)
  CALL OK(IsClose(ans, [(1.0_DFP, 0.0_DFP), (1.0_DFP, 0.0_DFP), &
                        (1.0_DFP, 0.0_DFP), (1.0_DFP, 0.0_DFP)]), &
          "FFT of a pulse is flat")

  ! a constant has only the frequency zero
  x = (1.0_DFP, 0.0_DFP)
  ans = FFT(x)
  CALL OK(IsClose(ans, [(4.0_DFP, 0.0_DFP), (0.0_DFP, 0.0_DFP), &
                        (0.0_DFP, 0.0_DFP), (0.0_DFP, 0.0_DFP)]), &
          "FFT of a constant has only the frequency zero")
END BLOCK

! Test 3: a vector of length 1 is unchanged
BLOCK
  COMPLEX(DFPC) :: x(1), ans(1)

  x = (2.0_DFP, -3.0_DFP)
  ans = FFT(x)
  CALL OK(IsClose(ans, x), "FFT of a vector of length 1")
END BLOCK

! Test 4: the scaling options
BLOCK
  INTEGER(I4B), PARAMETER :: n = 12
  COMPLEX(DFPC) :: x(n), exact(n)

  x = TestData(n)
  exact = NaiveDFT(x)

  CALL OK(IsClose(FFT(x, scale=fftOpt%backward), exact), &
          "FFT with scale backward is not scaled")
  CALL OK(IsClose(FFT(x, scale=fftOpt%ortho), &
                  exact / SQRT(REAL(n, DFP))), &
          "FFT with scale ortho is scaled by 1/sqrt(n)")
  CALL OK(IsClose(FFT(x, scale=fftOpt%forward), exact / REAL(n, DFP)), &
          "FFT with scale forward is scaled by 1/n")
END BLOCK

! Test 5: FFT_ writes into an array of the caller
BLOCK
  INTEGER(I4B), PARAMETER :: n = 10
  COMPLEX(DFPC), PARAMETER :: fill = (-1.0_DFP, -1.0_DFP)
  COMPLEX(DFPC) :: x(n), x0(n), ans(n + 3)
  INTEGER(I4B) :: tsize

  x = TestData(n)
  x0 = x
  ans = fill
  CALL FFT_(x, ans, tsize)
  CALL OK(tsize .EQ. n, "FFT_ returns tsize")
  CALL OK(IsClose(ans(1:n), NaiveDFT(x)), "FFT_ matches the plain DFT")
  CALL OK(ALL(ans(n + 1:) .EQ. fill), "FFT_ writes only ans(1:tsize)")
  CALL OK(ALL(x .EQ. x0), "FFT_ does not change x")

  CALL FFT_(x, ans, tsize, scale=fftOpt%ortho)
  CALL OK(IsClose(ans(1:n), NaiveDFT(x) / SQRT(REAL(n, DFP))), &
          "FFT_ with scale ortho")
END BLOCK

! Test 6: FFT of a strided section of an array
BLOCK
  COMPLEX(DFPC) :: x(16), ans(8)

  x = TestData(16)
  ans = FFT(x(1:16:2))
  CALL OK(IsClose(ans, NaiveDFT(x(1:16:2))), &
          "FFT of a section with stride 2")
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

! Converts an integer to a string.
FUNCTION Int2Str(i) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(20) :: buf

  WRITE (buf, '(I0)') i
  ans = TRIM(buf)
END FUNCTION Int2Str

END PROGRAM main
