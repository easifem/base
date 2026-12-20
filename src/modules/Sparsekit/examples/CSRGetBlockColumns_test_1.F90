!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the block columns of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBlockColumns
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(7), ia(4), nc, kvstc(4), iwk(4)

! The work array must be zero before the first call
iwk = 0

! Test 1: each row has elements in both columns 1 and 2, or in none of them
!   | x x x |
!   | x x x |
!   | . . x |
ja = [1, 2, 3, 1, 2, 3, 3]
ia = [1, 4, 7, 8]
CALL CSRGetBlockColumns(3, ia, ja, nc, kvstc, iwk)
CALL OK(nc .EQ. 2, "number of block columns")
CALL OK(ALL(kvstc(1:3) .EQ. [1, 3, 4]), &
        "first column of each block column")
CALL OK(ALL(iwk .EQ. 0), "the work array is zero again")

! Test 2: no neighbouring columns belong together
!   | x . x |
!   | . x . |
!   | x . x |
ja(1:5) = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
CALL CSRGetBlockColumns(3, ia, ja, nc, kvstc, iwk)
CALL OK(nc .EQ. 3, "single columns: number of block columns")
CALL OK(ALL(kvstc .EQ. [1, 2, 3, 4]), &
        "single columns: first column of each block column")

END PROGRAM main
