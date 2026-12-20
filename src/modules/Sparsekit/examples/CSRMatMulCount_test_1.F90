!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the nonzeros of a matrix product

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRMatMulCount
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(3), ia(3), jb(4), ib(4), ndegr(2), nnz, iw(2)

! The patterns of A, B and C = A * B are
!   | x . x |    | x . |    | x . |
!   | . x . |    | x x |    | x x |
!                | x . |
ja = [1, 3, 2]
ia = [1, 3, 4]
jb = [1, 1, 2, 1]
ib = [1, 2, 4, 5]
CALL CSRMatMulCount(2, 3, 2, ja, ia, jb, ib, ndegr, nnz, iw)

! Two products contribute to C(1, 1), but it counts as one nonzero
CALL OK(ALL(ndegr .EQ. [1, 2]), &
        "number of nonzeros in each row")
CALL OK(nnz .EQ. 3, "number of nonzeros")

END PROGRAM main
