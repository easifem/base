!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that Binom gives exact integers

PROGRAM main
USE BinomUtility, ONLY: Binom
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: C(15, 3) is exactly 455 for all integer and real kinds
BLOCK
  REAL(REAL32), PARAMETER :: one32 = 1.0_REAL32
  REAL(REAL64), PARAMETER :: one64 = 1.0_REAL64
  INTEGER(INT32) :: ans(8)
  ans(1) = INT(Binom(15_INT8, 3_INT8, one64), KIND=INT32)
  ans(2) = INT(Binom(15_INT16, 3_INT16, one64), KIND=INT32)
  ans(3) = INT(Binom(15_INT32, 3_INT32, one64), KIND=INT32)
  ans(4) = INT(Binom(15_INT64, 3_INT64, one64), KIND=INT32)
  ans(5) = INT(Binom(15_INT8, 3_INT8, one32), KIND=INT32)
  ans(6) = INT(Binom(15_INT16, 3_INT16, one32), KIND=INT32)
  ans(7) = INT(Binom(15_INT32, 3_INT32, one32), KIND=INT32)
  ans(8) = INT(Binom(15_INT64, 3_INT64, one32), KIND=INT32)
  CALL OK(ALL(ans .EQ. 455_INT32), "INT(C(15,3)) = 455")
END BLOCK

! Test 2: the Pascal triangle holds exactly up to n = 40
BLOCK
  REAL(REAL64), PARAMETER :: one = 1.0_REAL64
  REAL(REAL64) :: a, b, c
  INTEGER(INT32) :: n, k
  LOGICAL(LGT) :: isok
  isok = .TRUE.
  DO n = 1_INT32, 40_INT32
    DO k = 1_INT32, n - 1_INT32
      a = Binom(n, k, one)
      b = Binom(n - 1_INT32, k - 1_INT32, one)
      c = Binom(n - 1_INT32, k, one)
      isok = isok .AND. (ABS(a - b - c) .LE. 0.0_REAL64)
    END DO
  END DO
  CALL OK(isok, "C(n,k) = C(n-1,k-1) + C(n-1,k), exactly")
END BLOCK

END PROGRAM main
