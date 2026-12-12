!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Matmul_ for two matrices, and for a matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatmulUtility, ONLY: Matmul_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: a(2, 3), b(3, 4), x(3), y(2), mat(3, 5), vec(5)
INTEGER(I4B) :: nrow, ncol, tsize, ii

a = RESHAPE([(REAL(ii, DFP), ii=1, 6)], [2_I4B, 3_I4B])
b = RESHAPE([(0.5_DFP * REAL(ii, DFP), ii=1, 12)], [3_I4B, 4_I4B])
x = [1.0_DFP, -2.0_DFP, 3.0_DFP]
y = [2.0_DFP, -1.0_DFP]

! two matrices, ans is larger than needed
mat = 9.0_DFP
CALL Matmul_(a, b, mat, nrow, ncol)
CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 4_I4B, "r2_r2: size")
CALL OK(ALL(ABS(mat(1:2, 1:4) - MATMUL(a, b)) .LT. tol), "r2_r2: values")
CALL OK(ALL(mat(3, :) .EQ. 9.0_DFP) .AND. ALL(mat(:, 5) .EQ. 9.0_DFP), &
        "r2_r2: rest is untouched")

! matrix and vector
vec = 9.0_DFP
CALL Matmul_(a, x, vec, tsize)
CALL OK(tsize .EQ. 2_I4B, "r2_r1: size")
CALL OK(ALL(ABS(vec(1:2) - MATMUL(a, x)) .LT. tol), "r2_r1: values")
CALL OK(ALL(vec(3:5) .EQ. 9.0_DFP), "r2_r1: rest is untouched")

! vector and matrix
vec = 9.0_DFP
CALL Matmul_(y, a, vec, tsize)
CALL OK(tsize .EQ. 3_I4B, "r1_r2: size")
CALL OK(ALL(ABS(vec(1:3) - MATMUL(y, a)) .LT. tol), "r1_r2: values")
CALL OK(ALL(vec(4:5) .EQ. 9.0_DFP), "r1_r2: rest is untouched")

END PROGRAM main
