!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing Execute of FFTPlan_, which allocates ans
!
! Execute allocates ans to the shape of the result. It keeps an ans of
! the right shape, and reallocates an ans of another shape.

PROGRAM main
USE BaseType, ONLY: FFTPlan_
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: DEALLOCATE
USE FFT_Method, ONLY: Execute
USE FFT_Method, ONLY: FFT
USE FFT_Method, ONLY: IFFT
USE FFT_Method, ONLY: Initiate
USE FFT_Method, ONLY: RFFT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FFTPlan_) :: plan

! Test 1: fft of rank 1 allocates ans, then keeps it in a loop
BLOCK
  INTEGER(I4B), PARAMETER :: n = 10
  COMPLEX(DFPC) :: x(n)
  COMPLEX(DFPC), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: step
  LOGICAL(LGT) :: isok

  CALL Initiate(plan, dims=[n], transform=fftOpt%fft)
  x = ComplexData(n, 1)
  CALL Execute(plan, x, ans)
  CALL OK(ALLOCATED(ans), "Execute allocates ans")
  CALL OK(SIZE(ans) .EQ. n, "Execute gives ans the size of the result")
  CALL OK(IsCloseC(ans, FFT(x)), "Execute of fft, rank 1")

  isok = .TRUE.
  DO step = 2, 4
    x = ComplexData(n, step)
    CALL Execute(plan, x, ans)
    isok = isok .AND. IsCloseC(ans, FFT(x))
  END DO
  CALL OK(isok, "Execute of fft, rank 1, in a loop")
END BLOCK

! Test 2: an ans of another shape is reallocated
BLOCK
  COMPLEX(DFPC) :: x(4, 6)
  COMPLEX(DFPC), ALLOCATABLE :: ans(:, :)

  ALLOCATE (ans(2, 9))
  CALL Initiate(plan, dims=[4, 6], transform=fftOpt%ifft, &
                scale=fftOpt%ortho)
  x = RESHAPE(ComplexData(24, 2), [4, 6])
  CALL Execute(plan, x, ans)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 6]), "Execute reallocates ans")
  CALL OK(IsCloseC(RESHAPE(ans, [24]), &
                   RESHAPE(IFFT(x, scale=fftOpt%ortho), [24])), &
          "Execute of ifft, rank 2, scale ortho")
END BLOCK

! Test 3: fft of rank 3
BLOCK
  COMPLEX(DFPC) :: x(3, 4, 5)
  COMPLEX(DFPC), ALLOCATABLE :: ans(:, :, :)

  CALL Initiate(plan, dims=[3, 4, 5], transform=fftOpt%fft)
  x = RESHAPE(ComplexData(60, 3), [3, 4, 5])
  CALL Execute(plan, x, ans)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 4, 5]), "Execute of fft, rank 3, shape")
  CALL OK(IsCloseC(RESHAPE(ans, [60]), RESHAPE(FFT(x), [60])), &
          "Execute of fft, rank 3")
END BLOCK

! Test 4: rfft of rank 1, 2 and 3 gives the half spectrum
BLOCK
  REAL(DFP) :: x1(9), x2(6, 4), x3(5, 4, 3)
  COMPLEX(DFPC), ALLOCATABLE :: a1(:), a2(:, :), a3(:, :, :)

  x1 = RealData(9, 1)
  CALL Initiate(plan, dims=[9], transform=fftOpt%rfft)
  CALL Execute(plan, x1, a1)
  CALL OK(SIZE(a1) .EQ. 5, "Execute of rfft, rank 1, size n/2+1")
  CALL OK(IsCloseC(a1, RFFT(x1)), "Execute of rfft, rank 1")

  x2 = RESHAPE(RealData(24, 2), [6, 4])
  CALL Initiate(plan, dims=[6, 4], transform=fftOpt%rfft)
  CALL Execute(plan, x2, a2)
  CALL OK(ALL(SHAPE(a2) .EQ. [4, 4]), "Execute of rfft, rank 2, shape")
  CALL OK(IsCloseC(RESHAPE(a2, [16]), RESHAPE(RFFT(x2), [16])), &
          "Execute of rfft, rank 2")

  x3 = RESHAPE(RealData(60, 3), [5, 4, 3])
  CALL Initiate(plan, dims=[5, 4, 3], transform=fftOpt%rfft)
  CALL Execute(plan, x3, a3)
  CALL OK(ALL(SHAPE(a3) .EQ. [3, 4, 3]), "Execute of rfft, rank 3, shape")
  CALL OK(IsCloseC(RESHAPE(a3, [36]), RESHAPE(RFFT(x3), [36])), &
          "Execute of rfft, rank 3")
END BLOCK

! Test 5: irfft of rank 1, 2 and 3 gives the real data back
BLOCK
  REAL(DFP) :: x1(8), x2(5, 4), x3(4, 3, 2)
  REAL(DFP), ALLOCATABLE :: y1(:), y2(:, :), y3(:, :, :)

  x1 = RealData(8, 1)
  CALL Initiate(plan, dims=[8], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x1), y1)
  CALL OK(SIZE(y1) .EQ. 8, "Execute of irfft, rank 1, size n")
  CALL OK(IsCloseR(y1, x1), "Execute of irfft, rank 1")

  x2 = RESHAPE(RealData(20, 2), [5, 4])
  CALL Initiate(plan, dims=[5, 4], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x2), y2)
  CALL OK(ALL(SHAPE(y2) .EQ. [5, 4]), "Execute of irfft, rank 2, shape")
  CALL OK(IsCloseR(RESHAPE(y2, [20]), RESHAPE(x2, [20])), &
          "Execute of irfft, rank 2")

  x3 = RESHAPE(RealData(24, 3), [4, 3, 2])
  CALL Initiate(plan, dims=[4, 3, 2], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x3), y3)
  CALL OK(ALL(SHAPE(y3) .EQ. [4, 3, 2]), &
          "Execute of irfft, rank 3, shape")
  CALL OK(IsCloseR(RESHAPE(y3, [24]), RESHAPE(x3, [24])), &
          "Execute of irfft, rank 3")
END BLOCK

CALL DEALLOCATE(plan)

CONTAINS

! Returns n complex numbers; seed changes the values.
FUNCTION ComplexData(n, seed) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n, seed
  COMPLEX(DFPC) :: ans(n)
  INTEGER(I4B) :: j

  DO j = 1, n
    ans(j) = CMPLX(SIN(1.3_DFP * j + seed), COS(0.7_DFP * j * seed), &
                   KIND=DFPC)
  END DO
END FUNCTION ComplexData

! Returns n real numbers; seed changes the values.
FUNCTION RealData(n, seed) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n, seed
  REAL(DFP) :: ans(n)
  INTEGER(I4B) :: j

  DO j = 1, n
    ans(j) = SIN(1.3_DFP * j + seed) + 0.1_DFP * j
  END DO
END FUNCTION RealData

! True if complex a and b agree to a tolerance relative to b.
FUNCTION IsCloseC(a, b) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsCloseC

! True if real a and b agree to a tolerance relative to b.
FUNCTION IsCloseR(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsCloseR

END PROGRAM main
