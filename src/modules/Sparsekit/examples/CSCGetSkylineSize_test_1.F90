!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the elements in skyline storage

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCGetSkylineSize
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The pattern by columns is in ja and ia, and by rows in jao and iao
INTEGER(I4B) :: ja(6), ia(4), jao(6), iao(4), nsky

! Test 1: the rows of the lower part need 1, 2 and 1 elements, and the
! columns of the upper part 1, 2 and 2. The diagonal counts only once.
!   | x x 0 |
!   | x x x |
!   | 0 0 x |
ja = [1, 2, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
jao = [1, 2, 1, 2, 3, 3]
iao = [1, 3, 6, 7]
CALL CSCGetSkylineSize(3, .FALSE., ja, ia, jao, iao, nsky)
CALL OK(nsky .EQ. 6, "nonsymmetric matrix")

! Test 2: the lower triangle of a symmetric matrix. The rows need 1, 2 and
! 3 elements, because the skyline also stores the zero in row 3.
!   | x     |
!   | x x   |
!   | x 0 x |
ja(1:5) = [1, 2, 3, 2, 3]
ia = [1, 4, 5, 6]
jao(1:5) = [1, 1, 2, 1, 3]
iao = [1, 2, 4, 6]
CALL CSCGetSkylineSize(3, .TRUE., ja, ia, jao, iao, nsky)
CALL OK(nsky .EQ. 6, "symmetric matrix")

END PROGRAM main
