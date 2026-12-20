!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract a block of a sparse matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetSubmatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
REAL(DFP) :: a(7), ao(4)
INTEGER(I4B) :: ja(7), ia(4), jao(4), iao(4), nr, nc

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]

! Test 1: rows 2 to 3 and columns 2 to 3
CALL CSRGetSubmatrix(1, 2, 3, 2, 3, a, ja, ia, nr, nc, ao, jao, iao)
CALL OK(nr .EQ. 2 .AND. nc .EQ. 2, "size of the block")
CALL OK(ALL(ABS(ao - [4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 2, 1, 2]), &
        "column indices start from 1")
CALL OK(ALL(iao(1:3) .EQ. [1, 3, 5]), &
        "row starts")

! Test 2: rows 1 to 2 of column 3. Row 1 has no element there.
CALL CSRGetSubmatrix(1, 1, 2, 3, 3, a, ja, ia, nr, nc, ao, jao, iao)
CALL OK(nr .EQ. 2 .AND. nc .EQ. 1, "one column: size of the block")
CALL OK(ALL(iao(1:3) .EQ. [1, 1, 2]), &
        "one column: row starts")
CALL OK(ALL(ABS(ao(1:1) - [5.0_DFP]) .LT. tol), &
        "one column: value")
CALL OK(ALL(jao(1:1) .EQ. [1]), &
        "one column: column index")

! Test 3: the first row is after the last row
CALL CSRGetSubmatrix(1, 3, 2, 1, 3, a, ja, ia, nr, nc, ao, jao, iao)
CALL OK(nr .EQ. 0, "block without rows")

END PROGRAM main
