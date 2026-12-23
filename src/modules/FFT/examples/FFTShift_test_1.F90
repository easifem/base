!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing FFTShift and IFFTShift for vectors and matrices

PROGRAM main
USE FFT_Method, ONLY: FFTFreq
USE FFT_Method, ONLY: FFTShift
USE FFT_Method, ONLY: IFFTShift
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: real vectors of even and odd size
BLOCK
  REAL(DFP) :: x4(4), x5(5)

  x4 = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  x5 = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]

  CALL OK(ALL(FFTShift(x4) .EQ. [3.0_DFP, 4.0_DFP, 1.0_DFP, 2.0_DFP]), &
          "FFTShift of a vector of size 4")
  CALL OK(ALL(FFTShift(x5) .EQ. [4.0_DFP, 5.0_DFP, 1.0_DFP, 2.0_DFP, &
                                 3.0_DFP]), &
          "FFTShift of a vector of size 5")
  CALL OK(ALL(IFFTShift(x5) .EQ. [3.0_DFP, 4.0_DFP, 5.0_DFP, 1.0_DFP, &
                                  2.0_DFP]), &
          "IFFTShift of a vector of size 5")
  CALL OK(ALL(IFFTShift(FFTShift(x5)) .EQ. x5), &
          "IFFTShift undoes FFTShift, size 5")
  CALL OK(ALL(IFFTShift(FFTShift(x4)) .EQ. x4), &
          "IFFTShift undoes FFTShift, size 4")
END BLOCK

! Test 2: the shifted frequencies are sorted
BLOCK
  REAL(DFP) :: f(7)

  f = FFTShift(FFTFreq(7))
  CALL OK(ALL(f(2:) .GT. f(:6)), "FFTShift sorts the frequencies, n = 7")
  CALL OK(f(4) .EQ. 0.0_DFP, "frequency zero is at entry n/2 + 1")
END BLOCK

! Test 3: complex vectors
BLOCK
  COMPLEX(DFPC) :: z(5)
  INTEGER(I4B) :: i

  z = [(CMPLX(i, -i, DFPC), i=1, 5)]
  CALL OK(ALL(FFTShift(z) .EQ. CSHIFT(z, -2)), "FFTShift of a complex vector")
  CALL OK(ALL(IFFTShift(FFTShift(z)) .EQ. z), &
          "IFFTShift undoes FFTShift, complex vector")
END BLOCK

! Test 4: real and complex matrices
BLOCK
  REAL(DFP) :: a(3, 4), b(3, 4)
  COMPLEX(DFPC) :: c(3, 4)
  INTEGER(I4B) :: i, j

  DO j = 1, 4
    DO i = 1, 3
      a(i, j) = REAL(10 * i + j, DFP)
    END DO
  END DO

  b = FFTShift(a)
  ! entry (1, 1) moves to (3/2 + 1, 4/2 + 1) = (2, 3)
  CALL OK(b(2, 3) .EQ. a(1, 1), "FFTShift of a matrix moves (1, 1)")
  CALL OK(ALL(IFFTShift(b) .EQ. a), "IFFTShift undoes FFTShift, matrix")

  c = CMPLX(a, -a, DFPC)
  CALL OK(ALL(FFTShift(c) .EQ. CMPLX(b, -b, DFPC)), &
          "FFTShift of a complex matrix")
  CALL OK(ALL(IFFTShift(FFTShift(c)) .EQ. c), &
          "IFFTShift undoes FFTShift, complex matrix")
END BLOCK

END PROGRAM main
