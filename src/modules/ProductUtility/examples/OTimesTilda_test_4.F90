!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: OTimesTilda_ with positional arguments

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ProductUtility, ONLY: OTimesTilda_
USE ProductUtility, ONLY: OuterProd
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(2), b(3), c(2), d(2)
REAL(DFP) :: vec(6), mat1(4, 6), mat2(4, 6)
INTEGER(I4B) :: tsize, nrow, ncol

a = [1.0_DFP, 2.0_DFP]
b = [3.0_DFP, 4.0_DFP, 5.0_DFP]
c = [1.0_DFP, -1.0_DFP]
d = [2.0_DFP, 3.0_DFP]

! The order is the same in every overload:
! operands, anscoeff, scale, ans, extents

! Test 1: two vectors, vec = 0 * vec + 2 * kron(a, b)
vec = 1.0_DFP
CALL OTimesTilda_(a, b, 0.0_DFP, 2.0_DFP, vec, tsize)
CALL OK(tsize .EQ. 6_I4B, "tsize")
CALL OK(ALL(ABS(vec - [6.0_DFP, 8.0_DFP, 10.0_DFP, 12.0_DFP, &
                       16.0_DFP, 20.0_DFP]) .LT. tol), "two vectors")

! Test 2: four vectors, the first entry is 2 * a(1) * b(1) * c(1) * d(1)
mat1 = 1.0_DFP
CALL OTimesTilda_(a, b, c, d, 0.0_DFP, 2.0_DFP, mat1, nrow, ncol)
CALL OK(nrow .EQ. 4_I4B .AND. ncol .EQ. 6_I4B, "nrow and ncol")
CALL OK(ABS(mat1(1, 1) - 12.0_DFP) .LT. tol, "four vectors, first entry")
CALL OK(ABS(mat1(4, 6) + 60.0_DFP) .LT. tol, "four vectors, last entry")

! Test 3: two matrices give the same result
mat2 = 1.0_DFP
CALL OTimesTilda_(OuterProd(a, b), OuterProd(c, d), 0.0_DFP, 2.0_DFP, &
                  mat2, nrow, ncol)
CALL OK(ALL(ABS(mat1 - mat2) .LT. tol), "two matrices")

END PROGRAM main
