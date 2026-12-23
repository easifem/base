!> author: Shion Shimizu
! date: 2026-12-23
! summary: Chebyshev coefficients of a function with the DCT of type I
!
! A smooth function on [-1, 1] has a Chebyshev series
!
!   f(x) = sum_{k=0}^{N} a_k T_k(x),   T_k(cos(t)) = cos(k t)
!
! At the Chebyshev points x_j = cos(pi j / N), j = 0, ..., N, the series
! is a sum of cosines. So the coefficients come from one cosine
! transform of type I:
!
!   a_k = DCT(f, type 1)_k / N,  and a_0 and a_N are halved
!
! This takes O(N log N) operations instead of O(N**2).
!
! 1. Sample f(x) = exp(x) at the N + 1 Chebyshev points.
! 2. DCT of type I gives the coefficients.
! 3. The series is evaluated at a new point and compared with exp.
!    The error falls very fast with the degree N.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE FFT_Method, ONLY: DCT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: degrees(3) = [4, 8, 12]
REAL(DFP), ALLOCATABLE :: a(:)
INTEGER(I4B) :: i

CALL Display("## Step 1 and 2: coefficients of exp(x), degree 12")

a = ChebyshevCoefficients(12)

! The coefficients of a smooth function fall very fast.
CALL Display(val=a(1:5), msg="a_0 to a_4", orient="row", full=.TRUE.)
CALL Display(val=a(13), msg="a_12 = ")

CALL Display("## Step 3: error of the series at x = 0.3")

DO i = 1, SIZE(degrees)
  a = ChebyshevCoefficients(degrees(i))
  CALL Display(val=ABS(Evaluate(a, 0.3_DFP) - EXP(0.3_DFP)), &
               msg="N = "//ToString(degrees(i))//", error = ")
END DO

CONTAINS

! Returns a_0, ..., a_N of exp(x) in ans(1:N+1).
FUNCTION ChebyshevCoefficients(nn) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nn
  REAL(DFP) :: ans(nn + 1)
  REAL(DFP) :: f(nn + 1)
  INTEGER(I4B) :: j

  ! Step 1: sample f at the Chebyshev points x_j = cos(pi j / N)
  DO j = 0, nn
    f(j + 1) = EXP(COS(Pi * j / nn))
  END DO

  ! Step 2: one cosine transform of type I, then halve both ends
  ans = DCT(f, dctType=fftOpt%type1) / nn
  ans(1) = ans(1) / 2.0_DFP
  ans(nn + 1) = ans(nn + 1) / 2.0_DFP
END FUNCTION ChebyshevCoefficients

! Sums the Chebyshev series with coefficients a at the point x.
FUNCTION Evaluate(a, x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  INTEGER(I4B) :: k

  ans = 0.0_DFP
  DO k = 0, SIZE(a) - 1
    ans = ans + a(k + 1) * COS(k * ACOS(x))
  END DO
END FUNCTION Evaluate

END PROGRAM main
