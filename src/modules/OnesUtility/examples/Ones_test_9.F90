!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Ones for a matrix whose shape is given by a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE OnesUtility, ONLY: Ones
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: ia(:, :)
INTEGER(INT8), ALLOCATABLE :: ib(:, :)
REAL(DFP), ALLOCATABLE :: ra(:, :)
REAL(DFP) :: b(4, 2)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! integer matrix of shape s = [2, 3]
ia = Ones([2_I4B, 3_I4B], 1_I4B)
CALL OK(ALL(SHAPE(ia) .EQ. [2_I4B, 3_I4B]), "shape (integer)")
CALL OK(ALL(ia .EQ. 1_I4B), "all entries are one (integer)")

ib = Ones([3_I4B, 1_I4B], 0_INT8)
CALL OK(ALL(SHAPE(ib) .EQ. [3_I4B, 1_I4B]), "shape (INT8)")
CALL OK(ALL(ib .EQ. 1_INT8), "all entries are one (INT8)")

! real matrix with the same shape as another matrix
b = 0.0_DFP
ra = Ones(SHAPE(b), 0.0_DFP)
CALL OK(ALL(SHAPE(ra) .EQ. SHAPE(b)), "shape is SHAPE(b)")
CALL OK(ALL(ABS(ra - 1.0_DFP) .LT. tol), "all entries are one (real)")
CALL OK(KIND(ra) .EQ. DFP, "kind of the result")

! zero size in one dimension
ra = Ones([0_I4B, 3_I4B], 1.0_DFP)
CALL OK(SIZE(ra) .EQ. 0_I4B, "zero size")

END PROGRAM main
