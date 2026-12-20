!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the block size of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBlockSize
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(8), ia(5), nblk

! Test 1: two full blocks of size 2
!   | x x | . . |
!   | x x | . . |
!   |-----|-----|
!   | . . | x x |
!   | . . | x x |
ja = [1, 2, 1, 2, 3, 4, 3, 4]
ia = [1, 3, 5, 7, 9]
CALL CSRGetBlockSize(4, ja, ia, nblk)
CALL OK(nblk .EQ. 2, "blocks of size 2")

! Test 2: a diagonal matrix has no larger blocks
ja(1:4) = [1, 2, 3, 4]
ia = [1, 2, 3, 4, 5]
CALL CSRGetBlockSize(4, ja, ia, nblk)
CALL OK(nblk .EQ. 1, "diagonal matrix")

END PROGRAM main
