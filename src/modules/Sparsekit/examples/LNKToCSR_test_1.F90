!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a linked list matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: LNKToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: jcol(5), istart(3), link(5), jao(5), iao(4)

! The elements can be in any order. The matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [5.0_DFP, 1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP]
jcol = [3, 3, 2, 1, 1]
link = [0, 0, 0, 2, 1]

! Test 1: row 1 starts at position 4 and continues at position 2
istart = [4, 3, 5]
CALL LNKToCSR(3, a, jcol, istart, link, ao, jao, iao)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: istart(2) = 0 makes row 2 empty
istart = [4, 0, 5]
CALL LNKToCSR(3, a, jcol, istart, link, ao, jao, iao)
CALL OK(ALL(ABS(ao(1:4) - [2.0_DFP, 1.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "empty row: values")
CALL OK(ALL(jao(1:4) .EQ. [1, 3, 1, 3]), &
        "empty row: column indices")
CALL OK(ALL(iao .EQ. [1, 3, 3, 5]), &
        "empty row: row starts")

END PROGRAM main
