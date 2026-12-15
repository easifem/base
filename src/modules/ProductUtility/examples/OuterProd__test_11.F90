!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: OuterProd_ with positional arguments for a rank-4 result

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ProductUtility, ONLY: OuterProd
USE ProductUtility, ONLY: OuterProd_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(2, 3), b(2), c(3), d(3, 2)
REAL(DFP) :: ans(2, 3, 2, 3), ans2(2, 3, 3, 2), ans3(2, 3, 2, 3)
INTEGER(I4B) :: dim1, dim2, dim3, dim4
INTEGER(I4B) :: ii

a = RESHAPE([(REAL(ii, DFP), ii=1, 6)], [2, 3])
b = [(REAL(ii, DFP), ii=1, 2)]
c = [(REAL(ii, DFP), ii=1, 3)]
d = RESHAPE([(REAL(ii, DFP), ii=1, 6)], [3, 2])

! The order is the same in every overload:
! operands, anscoeff, scale, ans, extents

! Test 1: matrix, vector and vector
ans = 1.0_DFP
CALL OuterProd_(a, b, c, 0.0_DFP, 2.0_DFP, ans, dim1, dim2, dim3, dim4)
CALL OK(ALL([dim1, dim2, dim3, dim4] .EQ. [2, 3, 2, 3]), "r2r1r1 extents")
CALL OK(ALL(ABS(ans - 2.0_DFP * OuterProd(a, b, c)) .LT. tol), &
        "r2r1r1 ans = 0 * ans + 2 * product")

! Test 2: matrix and matrix
ans2 = 1.0_DFP
CALL OuterProd_(a, d, 0.0_DFP, 2.0_DFP, ans2, dim1, dim2, dim3, dim4)
CALL OK(ALL([dim1, dim2, dim3, dim4] .EQ. [2, 3, 3, 2]), "r2r2 extents")
CALL OK(ALL(ABS(ans2 - 2.0_DFP * OuterProd(a, d)) .LT. tol), &
        "r2r2 ans = 0 * ans + 2 * product")

! Test 3: vector, vector and matrix
ans3 = 1.0_DFP
CALL OuterProd_(b, c, TRANSPOSE(d), 0.0_DFP, 2.0_DFP, ans3, &
                dim1, dim2, dim3, dim4)
CALL OK(ALL(ABS(ans3 - 2.0_DFP * OuterProd(b, c, TRANSPOSE(d))) &
            .LT. tol), "r1r1r2 ans = 0 * ans + 2 * product")

END PROGRAM main
