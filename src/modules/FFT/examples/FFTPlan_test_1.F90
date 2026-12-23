!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing Initiate, Execute, IsInitiated, Display and
!   DEALLOCATE of FFTPlan_
!
! A plan must give the same result as the simple routines FFT, IFFT,
! RFFT and IRFFT, also when it runs many times.

PROGRAM main
USE BaseType, ONLY: FFTPlan_
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: DEALLOCATE
USE FFT_Method, ONLY: Display
USE FFT_Method, ONLY: Execute
USE FFT_Method, ONLY: FFT
USE FFT_Method, ONLY: IFFT
USE FFT_Method, ONLY: Initiate
USE FFT_Method, ONLY: IRFFT
USE FFT_Method, ONLY: IsInitiated
USE FFT_Method, ONLY: RFFT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FFTPlan_) :: plan

! Test 1: a new plan is empty
BLOCK
  CALL OK(.NOT. IsInitiated(plan), "a new plan is not initiated")
END BLOCK

! Test 2: a plan of fft, rank 1, runs three times on new data
BLOCK
  INTEGER(I4B), PARAMETER :: n = 12
  COMPLEX(DFPC) :: x(n), ans(n)
  INTEGER(I4B) :: step
  LOGICAL(LGT) :: isok

  CALL Initiate(plan, dims=[n], transform=fftOpt%fft)
  CALL OK(IsInitiated(plan), "Initiate makes a plan")
  CALL Display(plan, "plan of fft, rank 1:")

  isok = .TRUE.
  DO step = 1, 3
    x = ComplexData(n, step)
    CALL Execute(plan, x, ans)
    isok = isok .AND. IsCloseC(ans, FFT(x))
  END DO
  CALL OK(isok, "Execute of fft, rank 1, three times")
END BLOCK

! Test 3: Initiate again with an ifft plan of rank 2, scale ortho
BLOCK
  COMPLEX(DFPC) :: x(4, 6), ans(4, 6)

  CALL Initiate(plan, dims=[4, 6], transform=fftOpt%ifft, &
                scale=fftOpt%ortho)
  x = RESHAPE(ComplexData(24, 1), [4, 6])
  CALL Execute(plan, x, ans)
  CALL OK(IsCloseC(RESHAPE(ans, [24]), &
                   RESHAPE(IFFT(x, scale=fftOpt%ortho), [24])), &
          "Execute of ifft, rank 2, scale ortho")
END BLOCK

! Test 4: fft of rank 3 with the planner measure
BLOCK
  COMPLEX(DFPC) :: x(3, 4, 5), ans(3, 4, 5)

  CALL Initiate(plan, dims=[3, 4, 5], transform=fftOpt%fft, &
                planner=fftOpt%measure)
  x = RESHAPE(ComplexData(60, 2), [3, 4, 5])
  CALL Execute(plan, x, ans)
  CALL OK(IsCloseC(RESHAPE(ans, [60]), RESHAPE(FFT(x), [60])), &
          "Execute of fft, rank 3, planner measure")
END BLOCK

! Test 5: rfft of rank 1, 2 and 3
BLOCK
  REAL(DFP) :: x1(9), x2(6, 4), x3(5, 4, 3)
  COMPLEX(DFPC) :: a1(5), a2(4, 4), a3(3, 4, 3)

  x1 = RealData(9, 1)
  CALL Initiate(plan, dims=[9], transform=fftOpt%rfft)
  CALL Execute(plan, x1, a1)
  CALL OK(IsCloseC(a1, RFFT(x1)), "Execute of rfft, rank 1")

  x2 = RESHAPE(RealData(24, 2), [6, 4])
  CALL Initiate(plan, dims=[6, 4], transform=fftOpt%rfft, &
                planner=fftOpt%patient)
  CALL Execute(plan, x2, a2)
  CALL OK(IsCloseC(RESHAPE(a2, [16]), RESHAPE(RFFT(x2), [16])), &
          "Execute of rfft, rank 2, planner patient")

  x3 = RESHAPE(RealData(60, 3), [5, 4, 3])
  CALL Initiate(plan, dims=[5, 4, 3], transform=fftOpt%rfft, &
                scale=fftOpt%forward)
  CALL Execute(plan, x3, a3)
  CALL OK(IsCloseC(RESHAPE(a3, [36]), &
                   RESHAPE(RFFT(x3, scale=fftOpt%forward), [36])), &
          "Execute of rfft, rank 3, scale forward")
END BLOCK

! Test 6: irfft of rank 1, 2 and 3 gives the real data back
BLOCK
  REAL(DFP) :: x1(8), y1(8), x2(5, 4), y2(5, 4), x3(4, 3, 2), y3(4, 3, 2)

  x1 = RealData(8, 1)
  CALL Initiate(plan, dims=[8], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x1), y1)
  CALL OK(IsCloseR(y1, x1), "Execute of irfft, rank 1")

  x2 = RESHAPE(RealData(20, 2), [5, 4])
  CALL Initiate(plan, dims=[5, 4], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x2), y2)
  CALL OK(IsCloseR(RESHAPE(y2, [20]), RESHAPE(x2, [20])), &
          "Execute of irfft, rank 2")

  x3 = RESHAPE(RealData(24, 3), [4, 3, 2])
  CALL Initiate(plan, dims=[4, 3, 2], transform=fftOpt%irfft)
  CALL Execute(plan, RFFT(x3), y3)
  CALL OK(IsCloseR(RESHAPE(y3, [24]), RESHAPE(IRFFT(RFFT(x3), 4), [24])), &
          "Execute of irfft, rank 3")
END BLOCK

! Test 7: fft of rank 2, ifft of rank 1 and rank 3
BLOCK
  COMPLEX(DFPC) :: x1(7), a1(7), x2(3, 5), a2(3, 5)
  COMPLEX(DFPC) :: x3(2, 3, 4), a3(2, 3, 4)

  x2 = RESHAPE(ComplexData(15, 3), [3, 5])
  CALL Initiate(plan, dims=[3, 5], transform=fftOpt%fft)
  CALL Execute(plan, x2, a2)
  CALL OK(IsCloseC(RESHAPE(a2, [15]), RESHAPE(FFT(x2), [15])), &
          "Execute of fft, rank 2")

  x1 = ComplexData(7, 4)
  CALL Initiate(plan, dims=[7], transform=fftOpt%ifft)
  CALL Execute(plan, x1, a1)
  CALL OK(IsCloseC(a1, IFFT(x1)), "Execute of ifft, rank 1")

  x3 = RESHAPE(ComplexData(24, 5), [2, 3, 4])
  CALL Initiate(plan, dims=[2, 3, 4], transform=fftOpt%ifft)
  CALL Execute(plan, x3, a3)
  CALL OK(IsCloseC(RESHAPE(a3, [24]), RESHAPE(IFFT(x3), [24])), &
          "Execute of ifft, rank 3")
END BLOCK

! Test 8: DEALLOCATE frees the plan, twice is harmless
BLOCK
  CALL DEALLOCATE(plan)
  CALL OK(.NOT. IsInitiated(plan), "DEALLOCATE frees the plan")
  CALL DEALLOCATE(plan)
  CALL OK(.NOT. IsInitiated(plan), "DEALLOCATE of an empty plan")
  CALL Display(plan, "plan after DEALLOCATE:")
END BLOCK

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
