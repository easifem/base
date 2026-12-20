!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the lengths of the rows and columns

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCGetRowColumnLengths
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(6), ia(4), iao(4)
INTEGER(I4B) :: nzmaxc, nzminc, nzmaxr, nzminr, nzcol, nzrow

! Test 1: ia points to the columns, and iao to the rows
!   | x x 0 |
!   | x x x |
!   | 0 0 x |
ja = [1, 2, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
iao = [1, 3, 6, 7]
CALL CSCGetRowColumnLengths(3, .FALSE., ja, ia, iao, nzmaxc, nzminc, &
  nzmaxr, nzminr, nzcol, nzrow)
CALL OK(nzmaxc .EQ. 2 .AND. nzminc .EQ. 2, "longest and shortest column")
CALL OK(nzmaxr .EQ. 3 .AND. nzminr .EQ. 1, "longest and shortest row")
CALL OK(nzcol .EQ. 0 .AND. nzrow .EQ. 0, "no empty column or row")

! Test 2: a symmetric matrix. The arrays contain its lower triangle.
!   | x x 0 |
!   | x x 0 |
!   | 0 0 0 |
ja(1:3) = [1, 2, 2]
ia = [1, 3, 4, 4]
iao = [1, 2, 4, 4]
CALL CSCGetRowColumnLengths(3, .TRUE., ja, ia, iao, nzmaxc, nzminc, nzmaxr, &
  nzminr, nzcol, nzrow)
CALL OK(nzmaxc .EQ. 2 .AND. nzmaxr .EQ. 2, "symmetric: complete rows")
CALL OK(nzminc .EQ. 0 .AND. nzminr .EQ. 0, "symmetric: shortest row")
CALL OK(nzcol .EQ. 1 .AND. nzrow .EQ. 1, "symmetric: one empty row")

END PROGRAM main
