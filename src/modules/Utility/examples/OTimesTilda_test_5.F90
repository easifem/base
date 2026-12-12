!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: OTimesTilda_ with anscoeff = 0 does not use the old ans

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ProductUtility, ONLY: OTimesTilda_
USE ProductUtility, ONLY: OuterProd
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: zero = 0.0_DFP, one = 1.0_DFP
REAL(DFP) :: a(2), b(2), nan
REAL(DFP) :: vec(5), mat1(4, 4), mat2(4, 4)
INTEGER(I4B) :: tsize, nrow, ncol

a = [1.0_DFP, 2.0_DFP]
b = [3.0_DFP, 4.0_DFP]
nan = IEEE_VALUE(one, IEEE_QUIET_NAN)

! Test 1: two vectors
vec = nan
CALL OTimesTilda_(a=a, b=b, anscoeff=zero, scale=one, ans=vec, tsize=tsize)
CALL OK(ALL(ABS(vec(1:4) - [3.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]) &
            .LT. tol), "two vectors")
CALL OK(IEEE_IS_NAN(vec(5)), "rest of ans is unchanged")

! Test 2: four vectors, the last entry is a(2) * b(2) * a(2) * b(2)
mat1 = nan
CALL OTimesTilda_(a=a, b=b, c=a, d=b, anscoeff=zero, scale=one, ans=mat1, &
                  nrow=nrow, ncol=ncol)
CALL OK(.NOT. ANY(IEEE_IS_NAN(mat1)), "four vectors, no NaN")
CALL OK(ABS(mat1(4, 4) - 64.0_DFP) .LT. tol, "four vectors, last entry")

! Test 3: two matrices give the same result
mat2 = nan
CALL OTimesTilda_(a=OuterProd(a, b), b=OuterProd(a, b), anscoeff=zero, &
                  scale=one, ans=mat2, nrow=nrow, ncol=ncol)
CALL OK(ALL(ABS(mat2 - mat1) .LT. tol), "two matrices")

END PROGRAM main
