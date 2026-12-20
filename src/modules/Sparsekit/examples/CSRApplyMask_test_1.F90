!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract the elements of a CSR matrix given by a mask

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSRApplyMask
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), c(3)
INTEGER(I4B) :: ja(5), ia(3), jmask(3), imask(3), jc(3), ic(3), ierr
LOGICAL(LGT) :: iw(3)

! The matrix and the mask are
!   | 1 2 0 |    | x . x |
!   | 4 5 6 |    | . x . |
a = [1.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 3]
ia = [1, 3, 6]
jmask = [1, 3, 2]
imask = [1, 3, 4]

! Test 1: the matrix has no element at position (1, 3) of the mask
CALL CSRApplyMask(2, 3, a, ja, ia, jmask, imask, c, jc, ic, iw, 3, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ic .EQ. [1, 2, 3]), &
        "row starts")
CALL OK(ALL(ABS(c(1:2) - [1.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jc(1:2) .EQ. [1, 2]), &
        "column indices")

! Test 2: there is room for one element only
CALL CSRApplyMask(2, 3, a, ja, ia, jmask, imask, c, jc, ic, iw, 1, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
