!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing DST, DST_, IDST and IDST_ for the four types
!
! The results are compared with the formulas in the docs of DST.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: DST
USE FFT_Method, ONLY: DST_
USE FFT_Method, ONLY: IDST
USE FFT_Method, ONLY: IDST_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 7
REAL(DFP) :: x(n)
INTEGER(I4B) :: j

x = [(SIN(1.3_DFP * j) + 0.1_DFP * j, j=1, n)]

! Test 1: each type matches its formula
BLOCK
  INTEGER(I4B) :: t

  DO t = 1, 4
    CALL OK(IsClose(DST(x, dstType=t), NaiveDST(x, t)), &
            "DST matches the formula, type "//CHAR(48 + t))
  END DO
END BLOCK

! Test 2: the default type is 2
BLOCK
  CALL OK(IsClose(DST(x), DST(x, dstType=fftOpt%type2)), &
          "the default type of DST is 2")
END BLOCK

! Test 3: IDST undoes DST for each type
BLOCK
  INTEGER(I4B) :: t

  DO t = 1, 4
    CALL OK(IsClose(IDST(DST(x, dstType=t), dstType=t), x), &
            "IDST undoes DST, type "//CHAR(48 + t))
  END DO
END BLOCK

! Test 4: DST_ and IDST_ write into an array of the caller
BLOCK
  REAL(DFP) :: y(n), z(n + 2)
  INTEGER(I4B) :: tsize

  CALL DST_(x, y, tsize, dstType=fftOpt%type1)
  CALL OK(tsize .EQ. n, "DST_ returns tsize")
  CALL OK(IsClose(y, NaiveDST(x, 1)), "DST_ matches the formula, type 1")
  z = -1.0_DFP
  CALL IDST_(y, z, tsize, dstType=fftOpt%type1)
  CALL OK(IsClose(z(1:tsize), x), "IDST_ undoes DST_, type 1")
  CALL OK(ALL(z(n + 1:) .EQ. -1.0_DFP), "IDST_ writes only ans(1:tsize)")
END BLOCK

! Test 5: a sine sampled inside (0, pi) has one nonzero entry, type 1
BLOCK
  REAL(DFP) :: s(n), exact(n)

  s = [(SIN(3.0_DFP * Pi * j / (n + 1)), j=1, n)]
  exact = 0.0_DFP
  exact(3) = REAL(n + 1, DFP)
  CALL OK(IsClose(DST(s, dstType=fftOpt%type1), exact), &
          "DST of type 1 of a sine")
END BLOCK

! Test 6: vectors of size 1, all types
BLOCK
  INTEGER(I4B) :: t

  DO t = 1, 4
    CALL OK(IsClose(DST([1.5_DFP], dstType=t), NaiveDST([1.5_DFP], t)), &
            "DST of size 1, type "//CHAR(48 + t))
    CALL OK(IsClose(IDST(DST([1.5_DFP], dstType=t), dstType=t), &
                    [1.5_DFP]), &
            "IDST undoes DST of size 1, type "//CHAR(48 + t))
  END DO
END BLOCK

CONTAINS

! Sine transform of type t from its formula.
FUNCTION NaiveDST(x, t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  INTEGER(I4B), INTENT(IN) :: t
  REAL(DFP) :: ans(SIZE(x))
  INTEGER(I4B) :: j, k, m

  m = SIZE(x)
  DO k = 0, m - 1
    SELECT CASE (t)
    CASE (1)
      ans(k + 1) = 0.0_DFP
      DO j = 0, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     SIN(Pi * (j + 1) * (k + 1) / (m + 1))
      END DO
    CASE (2)
      ans(k + 1) = 0.0_DFP
      DO j = 0, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     SIN(Pi * (j + 0.5_DFP) * (k + 1) / m)
      END DO
    CASE (3)
      ans(k + 1) = (-1.0_DFP)**k * x(m)
      DO j = 0, m - 2
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     SIN(Pi * (j + 1) * (k + 0.5_DFP) / m)
      END DO
    CASE (4)
      ans(k + 1) = 0.0_DFP
      DO j = 0, m - 1
        ans(k + 1) = ans(k + 1) + 2.0_DFP * x(j + 1) * &
                     SIN(Pi * (j + 0.5_DFP) * (k + 0.5_DFP) / m)
      END DO
    CASE DEFAULT
      ans(k + 1) = 0.0_DFP
    END SELECT
  END DO
END FUNCTION NaiveDST

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsClose

END PROGRAM main
