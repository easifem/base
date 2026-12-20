!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Reorder a matrix by its components

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRPermuteConnectedComponents
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix has three components: the rows 1 and 3, the rows 2 and 5, and
! the isolated row 4
!   | 1 0 2 0 0 |
!   | 0 3 0 0 0 |
!   | 0 0 4 0 0 |
!   | 0 0 0 5 0 |
!   | 0 6 0 0 7 |
REAL(DFP) :: a(7)
INTEGER(I4B) :: ja(7), ia(6), nsbloc(0:3), lpw(5), izs(37), nbloc, ier

a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 3, 2, 3, 4, 2, 5]
ia = [1, 3, 4, 5, 6, 8]

! Test 1: the work array is too small, so nothing changes
nbloc = 1
nsbloc(0:1) = [0, 5]
lpw = [1, 2, 3, 4, 5]
CALL CSRPermuteConnectedComponents(5, nbloc, 3, nsbloc, 1, lpw, a, ja, ia, &
  0, ier, izs, 10)
CALL OK(ier .LT. 0, "small work array: error")
CALL OK(nbloc .EQ. 1, "small work array: one block")
CALL OK(ALL(ja .EQ. [1, 3, 2, 3, 4, 2, 5]), &
        "small work array: same matrix")

! Test 2: the new matrix is block diagonal
!   | 1 2 0 0 0 |
!   | 0 4 0 0 0 |
!   | 0 0 3 0 0 |
!   | 0 0 6 7 0 |
!   | 0 0 0 0 5 |
CALL CSRPermuteConnectedComponents(5, nbloc, 3, nsbloc, 1, lpw, a, ja, ia, &
  0, ier, izs, 37)
CALL OK(ier .EQ. 0 .AND. nbloc .EQ. 3, "number of blocks")
CALL OK(ALL(nsbloc .EQ. [0, 2, 4, 5]), &
        "last row of each block")
CALL OK(ALL(lpw .EQ. [1, 3, 2, 5, 4]), &
        "permutation")
CALL OK(ALL(ia .EQ. [1, 3, 4, 5, 7, 8]), &
        "row starts")
CALL OK(ALL(ja .EQ. [1, 2, 2, 3, 3, 4, 5]), &
        "column indices")
CALL OK(ALL(ABS(a - &
            [1.0_DFP, 2.0_DFP, 4.0_DFP, 3.0_DFP, 6.0_DFP, 7.0_DFP, &
              5.0_DFP]) .LT. tol), &
        "values")

END PROGRAM main
