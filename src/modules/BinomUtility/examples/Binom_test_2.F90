!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Values and identities of the binomial coefficients from Binom
!
! Description:
!   Binom returns a real number. The value can differ from the exact
!   integer by a rounding error, so the checks use a tolerance.

PROGRAM main
USE BinomUtility, ONLY: Binom
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: one = 1.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP

! Test 1: the result is exactly one when k is zero
BLOCK
  CALL OK(Binom(n=0_I4B, k=0_I4B, kind=one) .EQ. one, "C(0,0) = 1")
  CALL OK(Binom(n=10_I4B, k=0_I4B, kind=one) .EQ. one, "C(10,0) = 1")
END BLOCK

! Test 2: k = 1 and k = n
BLOCK
  CALL OK(IsClose(Binom(n=10_I4B, k=1_I4B, kind=one), 10.0_DFP), &
          "C(10,1) = 10")
  CALL OK(IsClose(Binom(n=1_I4B, k=1_I4B, kind=one), one), "C(1,1) = 1")
  CALL OK(IsClose(Binom(n=10_I4B, k=10_I4B, kind=one), one), &
          "C(10,10) = 1")
END BLOCK

! Test 3: known values
BLOCK
  CALL OK(IsClose(Binom(n=4_I4B, k=2_I4B, kind=one), 6.0_DFP), "C(4,2) = 6")
  CALL OK(IsClose(Binom(n=10_I4B, k=3_I4B, kind=one), 120.0_DFP), &
          "C(10,3) = 120")
  CALL OK(IsClose(Binom(n=15_I4B, k=3_I4B, kind=one), 455.0_DFP), &
          "C(15,3) = 455")
  CALL OK(IsClose(Binom(n=20_I4B, k=10_I4B, kind=one), 184756.0_DFP), &
          "C(20,10) = 184756")
END BLOCK

! Test 4: NINT gives the exact integer
BLOCK
  INTEGER(I4B) :: ans
  ans = NINT(Binom(n=15_I4B, k=3_I4B, kind=one), KIND=I4B)
  CALL OK(ans .EQ. 455_I4B, "NINT of C(15,3) is 455")
END BLOCK

! Test 5: the result is zero when k is greater than n
BLOCK
  CALL OK(Binom(n=4_I4B, k=5_I4B, kind=one) .EQ. 0.0_DFP, "C(4,5) = 0")
  CALL OK(Binom(n=4_I4B, k=7_I4B, kind=one) .EQ. 0.0_DFP, "C(4,7) = 0")
  CALL OK(Binom(n=0_I4B, k=2_I4B, kind=one) .EQ. 0.0_DFP, "C(0,2) = 0")
END BLOCK

! Test 6: symmetry, C(n,k) = C(n,n-k)
BLOCK
  INTEGER(I4B), PARAMETER :: n = 12
  INTEGER(I4B) :: k
  LOGICAL :: isok

  isok = .TRUE.
  DO k = 0, n
    isok = isok .AND. IsClose(Binom(n=n, k=k, kind=one), &
                              Binom(n=n, k=n - k, kind=one))
  END DO
  CALL OK(isok, "C(12,k) = C(12,12-k)")
END BLOCK

! Test 7: Pascal rule, C(n,k) = C(n-1,k-1) + C(n-1,k)
BLOCK
  INTEGER(I4B) :: n, k
  LOGICAL :: isok

  isok = .TRUE.
  DO n = 1, 15
    DO k = 1, n
      isok = isok .AND. IsClose(Binom(n=n, k=k, kind=one), &
                                Binom(n=n - 1, k=k - 1, kind=one) + &
                                Binom(n=n - 1, k=k, kind=one))
    END DO
  END DO
  CALL OK(isok, "Pascal rule for n = 1, ..., 15")
END BLOCK

! Test 8: the sum over k is 2**n
BLOCK
  INTEGER(I4B), PARAMETER :: n = 10
  INTEGER(I4B) :: k
  REAL(DFP) :: total

  total = 0.0_DFP
  DO k = 0, n
    total = total + Binom(n=n, k=k, kind=one)
  END DO
  CALL OK(IsClose(total, 1024.0_DFP), "Sum of C(10,k) is 1024")
END BLOCK

! Test 9: the value of kind does not change the result
BLOCK
  REAL(DFP) :: ans1, ans2
  ans1 = Binom(n=9_I4B, k=4_I4B, kind=one)
  ans2 = Binom(n=9_I4B, k=4_I4B, kind=0.0_DFP)
  CALL OK(ans1 .EQ. ans2, "The value of kind is not used")
END BLOCK

CONTAINS

!----------------------------------------------------------------------------
!                                                                   IsClose
!----------------------------------------------------------------------------

PURE FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a
  !! first value
  REAL(DFP), INTENT(IN) :: b
  !! second value
  LOGICAL :: ans
  !! true when the relative difference is less than tol
  ans = ABS(a - b) .LT. tol * MAX(one, ABS(b))
END FUNCTION IsClose

END PROGRAM main
