!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the nonzeros of a matrix sum

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddCount
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(3), ia(3), jb(3), ib(3), ndegr(2), nnz, iw(3)

! The patterns of A, B and C = A + B are
!   | x . x |    | x x . |    | x x x |
!   | . x . |    | . x . |    | . x . |
ja = [1, 3, 2]
ia = [1, 3, 4]
jb = [1, 2, 2]
ib = [1, 3, 4]
CALL CSRAddCount(2, 3, ja, ia, jb, ib, ndegr, nnz, iw)

CALL OK(ALL(ndegr .EQ. [3, 1]), &
        "number of nonzeros in each row")
CALL OK(nnz .EQ. 4, "number of nonzeros")

END PROGRAM main
