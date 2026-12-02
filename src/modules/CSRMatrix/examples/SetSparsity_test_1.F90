!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetSparsity row by row, then SetSparsity(obj) to finish
!
! Description:
!   A 4 x 4 matrix with one scalar DOF. The column indices of each row
!   are given with SetSparsity(obj, row, col), unsorted and with
!   repeats; row 1 is given twice and row 3 not at all. The final call
!   SetSparsity(obj) builds IA and JA, sorts and removes repeats in each
!   row, and allocates A with one zero value for each stored entry.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, ncol=4_I4B, nrow=4_I4B)

! columns of each row: unsorted, with repeats
CALL SetSparsity(obj=mat, row=1_I4B, col=[3_I4B, 1_I4B, 1_I4B])
CALL SetSparsity(obj=mat, row=2_I4B, col=[2_I4B, 4_I4B, 1_I4B])
CALL SetSparsity(obj=mat, row=4_I4B, col=[4_I4B])
! a second call on row 1 adds column 2 to it
CALL SetSparsity(obj=mat, row=1_I4B, col=[2_I4B])

! Test 1: the pattern is locked only after SetSparsity(obj)
CALL OK(.NOT. mat%csr%isSparsityLock, "pattern is open before final")

CALL SetSparsity(mat)

! Test 2: number of stored entries, repeats removed
CALL OK(mat%csr%nnz .EQ. 7_I4B, "nnz")

! Test 3: row pointers; row 3 is empty
CALL OK(ALL(mat%csr%IA .EQ. [1, 4, 7, 7, 8]), "IA")

! Test 4: column indices are sorted in each row
CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 3, 1, 2, 4, 4]), "JA")

! Test 5: A has one zero value for each stored entry
CALL OK(SIZE(mat%A) .EQ. 7_I4B, "size of A")
CALL OK(ALL(mat%A .EQ. 0.0_DFP), "A is zero")

! Test 6: flags after the final call
CALL OK(mat%csr%isSparsityLock, "pattern is locked")
CALL OK(mat%csr%isSorted, "pattern is sorted")

! Test 7: a second SetSparsity(obj) does not change the pattern
CALL SetSparsity(mat)
CALL OK(mat%csr%nnz .EQ. 7_I4B, "second final call: nnz")
CALL OK(ALL(mat%csr%IA .EQ. [1, 4, 7, 7, 8]), "second final call: IA")
CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 3, 1, 2, 4, 4]), &
        "second final call: JA")

CALL DEALLOCATE(mat)

END PROGRAM main
