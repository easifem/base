!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: OuterProd_ with anscoeff = 0 does not use the old ans

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ProductUtility, ONLY: OuterProd
USE ProductUtility, ONLY: OuterProd_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: zero = 0.0_DFP, one = 1.0_DFP
REAL(DFP) :: a(2), b(2), m(2, 2), nan
REAL(DFP) :: ans2(3, 3), ans3(2, 2, 2), ans4(2, 2, 2, 2)
INTEGER(I4B) :: nrow, ncol, dim1, dim2, dim3, dim4

a = [1.0_DFP, 2.0_DFP]
b = [3.0_DFP, 4.0_DFP]
m = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
nan = IEEE_VALUE(one, IEEE_QUIET_NAN)

! Test 1: two vectors
ans2 = nan
CALL OuterProd_(a=a, b=b, anscoeff=zero, scale=one, ans=ans2, &
                nrow=nrow, ncol=ncol)
CALL OK(ALL(ABS(ans2(1:2, 1:2) - OuterProd(a, b)) .LT. tol), "r1r1_")
CALL OK(ALL(IEEE_IS_NAN(ans2(3, :))) .AND. &
        ALL(IEEE_IS_NAN(ans2(:, 3))), "rest of ans is unchanged")

! Test 2: leading parts of two vectors
ans2 = nan
CALL OuterProd_(a=a, b=b, sizeA=2_I4B, sizeB=2_I4B, anscoeff=zero, &
                scale=one, ans=ans2, nrow=nrow, ncol=ncol)
CALL OK(ALL(ABS(ans2(1:2, 1:2) - OuterProd(a, b)) .LT. tol), "Safe r1r1_")

! Test 3: two matrix columns
ans2 = nan
CALL OuterProd_(a=m, b=m, rowA=2_I4B, rowB=2_I4B, iColA=1_I4B, &
                iColB=2_I4B, anscoeff=zero, scale=one, ans=ans2, &
                nrow=nrow, ncol=ncol)
CALL OK(ALL(ABS(ans2(1:2, 1:2) - OuterProd(m(:, 1), m(:, 2))) .LT. tol), &
        "Safe r1r1b_")

! Test 4: symmetric part
ans2 = nan
CALL OuterProd_(a=a, b=b, sym=.TRUE., anscoeff=zero, scale=one, &
                ans=ans2, nrow=nrow, ncol=ncol)
CALL OK(ALL(ABS(ans2(1:2, 1:2) - OuterProd(a, b, .TRUE.)) .LT. tol), &
        "r1r1s_")

! Test 5: matrix and vector
ans3 = nan
CALL OuterProd_(a=m, b=b, anscoeff=zero, scale=one, ans=ans3, &
                dim1=dim1, dim2=dim2, dim3=dim3)
CALL OK(ALL(ABS(ans3 - OuterProd(m, b)) .LT. tol), "r2r1_")

! Test 6: rank-4 result, which uses the rank-3 routine
ans4 = nan
CALL OuterProd_(a=m, b=m, anscoeff=zero, scale=one, ans=ans4, &
                dim1=dim1, dim2=dim2, dim3=dim3, dim4=dim4)
CALL OK(ALL(ABS(ans4 - OuterProd(m, m)) .LT. tol), "r2r2_")

END PROGRAM main
