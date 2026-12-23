!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing DCT, DCT_, IDCT and IDCT_ for the four types
!
! The results are compared with the formulas in the docs of DCT.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: DCT
USE FFT_Method, ONLY: DCT_
USE FFT_Method, ONLY: IDCT
USE FFT_Method, ONLY: IDCT_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP) :: x(n)
INTEGER(I4B) :: j

x = [(SIN(1.3_DFP * j) + 0.1_DFP * j, j=1, n)]

! Test 1: each type matches its formula
BLOCK
  INTEGER(I4B) :: t

  DO t = 1, 4
    CALL OK(IsClose(DCT(x, dctType=t), NaiveDCT(x, t)), &
            "DCT matches the formula, type "//CHAR(48 + t))
  END DO
END BLOCK

! Test 2: the default type is 2
BLOCK
  CALL OK(IsClose(DCT(x), DCT(x, dctType=fftOpt%type2)), &
          "the default type of DCT is 2")
END BLOCK

! Test 3: IDCT undoes DCT for each type
BLOCK
  INTEGER(I4B) :: t

  DO t = 1, 4
    CALL OK(IsClose(IDCT(DCT(x, dctType=t), dctType=t), x), &
            "IDCT undoes DCT, type "//CHAR(48 + t))
  END DO
END BLOCK

! Test 4: DCT_ and IDCT_ write into an array of the caller
BLOCK
  REAL(DFP) :: y(n), z(n + 2)
  INTEGER(I4B) :: tsize

  CALL DCT_(x, y, tsize, dctType=fftOpt%type3)
  CALL OK(tsize .EQ. n, "DCT_ returns tsize")
  CALL OK(IsClose(y, NaiveDCT(x, 3)), "DCT_ matches the formula, type 3")
  z = -1.0_DFP
  CALL IDCT_(y, z, tsize, dctType=fftOpt%type3)
  CALL OK(IsClose(z(1:tsize), x), "IDCT_ undoes DCT_, type 3")
  CALL OK(ALL(z(n + 1:) .EQ. -1.0_DFP), "IDCT_ writes only ans(1:tsize)")
END BLOCK

! Test 5: vectors of size 1, types 2 to 4
BLOCK
  INTEGER(I4B) :: t

  DO t = 2, 4
    CALL OK(IsClose(DCT([1.5_DFP], dctType=t), NaiveDCT([1.5_DFP], t)), &
            "DCT of size 1, type "//CHAR(48 + t))
    CALL OK(IsClose(IDCT(DCT([1.5_DFP], dctType=t), dctType=t), &
                    [1.5_DFP]), &
            "IDCT undoes DCT of size 1, type "//CHAR(48 + t))
  END DO
END BLOCK

CONTAINS

! Cosine transform of type t from its formula.
FUNCTION NaiveDCT(x, t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  INTEGER(I4B), INTENT(IN) :: t
  REAL(DFP) :: ans(SIZE(x))
  INTEGER(I4B) :: j, k, m

  m = SIZE(x)
  DO k = 0, m - 1
    SELECT CASE (t)
    CASE (1)
      ans(k + 1) = x(1) + (-1.0_DFP)**k * x(m)
      DO j = 1, m - 2
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     COS(Pi * j * k / (m - 1))
      END DO
    CASE (2)
      ans(k + 1) = 0.0_DFP
      DO j = 0, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     COS(Pi * (j + 0.5_DFP) * k / m)
      END DO
    CASE (3)
      ans(k + 1) = x(1)
      DO j = 1, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     COS(Pi * j * (k + 0.5_DFP) / m)
      END DO
    CASE (4)
      ans(k + 1) = 0.0_DFP
      DO j = 0, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     COS(Pi * (j + 0.5_DFP) * (k + 0.5_DFP) / m)
      END DO
    CASE DEFAULT
      ans(k + 1) = 0.0_DFP
    END SELECT
  END DO
END FUNCTION NaiveDCT

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsClose

END PROGRAM main
