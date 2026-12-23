!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: PermuteVector reorders a vector and undoes the ordering
!
! Description:
!   The ordering is set by hand. The result must follow PERM, and the
!   inverse must give the first vector again. The ordering of a vector and
!   of a matrix must agree: P (A x) = (P A P^T) (P x). A wrong size or an
!   empty ordering must not change y.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: Permute
USE CSRMatrix_Method, ONLY: PermuteVector
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: x(n) = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]
TYPE(CSRMatrix_) :: mat, matp
TYPE(SparseMatrixReOrdering_) :: reorder, empty
REAL(DFP) :: y(n), z(n), Ax(n), PAx(n), long(n + 2)

reorder%name = "manual"
reorder%PERM = [3, 1, 4, 2]
reorder%IPERM = [2, 4, 1, 3]

! Test 1: reorder and undo
CALL PermuteVector(reorder=reorder, x=x, y=y)
CALL OK(ALL(y .EQ. [30.0_DFP, 10.0_DFP, 40.0_DFP, 20.0_DFP]), "y = x(PERM)")
CALL PermuteVector(reorder=reorder, x=y, y=z, isInverse=.TRUE.)
CALL OK(ALL(z .EQ. x), "the inverse gives x again")

! Test 2: y can be longer than x
long = -1.0_DFP
CALL PermuteVector(reorder=reorder, x=x, y=long, isInverse=.FALSE.)
CALL OK(ALL(long(1:n) .EQ. y) .AND. ALL(long(n + 1:) .EQ. -1.0_DFP), &
        "long y: the other entries do not change")

! Test 3: rows (1, 2, 0, 0), (0, 3, 4, 0), (5, 0, 6, 0), (0, 7, 0, 8)
CALL Initiate(obj=mat, IA=[1, 3, 5, 7, 9], JA=[1, 2, 2, 3, 1, 3, 2, 4], &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
                 7.0_DFP, 8.0_DFP])
matp = Permute(obj=mat, rowPERM=reorder, colPERM=reorder)
CALL MatVec(obj=mat, x=x, y=Ax)
CALL PermuteVector(reorder=reorder, x=Ax, y=PAx)
CALL MatVec(obj=matp, x=y, y=z)
CALL OK(ALL(ABS(z - PAx) .LT. 1.0E-12_DFP), "same ordering as the matrix")

! Test 4: wrong input
z = -1.0_DFP
CALL PermuteVector(reorder=reorder, x=x(1:3), y=z)
CALL OK(ALL(z .EQ. -1.0_DFP), "x is too short: y does not change")
CALL PermuteVector(reorder=reorder, x=x, y=z(1:3))
CALL OK(ALL(z .EQ. -1.0_DFP), "y is too short: y does not change")
CALL PermuteVector(reorder=empty, x=x, y=z)
CALL OK(ALL(z .EQ. -1.0_DFP), "empty ordering: y does not change")

CALL DEALLOCATE(mat)
CALL DEALLOCATE(matp)

END PROGRAM main
