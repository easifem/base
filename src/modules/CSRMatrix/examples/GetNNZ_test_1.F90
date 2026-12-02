!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetNNZ of a CSR matrix
!
! Description:
!   GetNNZ returns the number of stored entries. It is checked for a
!   matrix built from IA, JA and A, for an empty matrix, and for a
!   matrix initiated with a given nnz.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! Test 1: matrix built from IA, JA and A
!   | 1 0 0 2 |
!   | 0 3 0 0 |
!   | 0 0 4 0 |
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
              IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], ncol=4)
CALL OK(GetNNZ(mat) .EQ. 4, "GetNNZ: matrix from IA, JA, A")

! Test 2: matrix initiated without nnz has no stored entries
CALL Initiate(obj=mat, ncol=4, nrow=3)
CALL OK(GetNNZ(mat) .EQ. 0, "GetNNZ: 0 when nnz is not given")

! Test 3: matrix initiated with nnz
CALL Initiate(obj=mat, ncol=4, nrow=3, nnz=7)
CALL OK(GetNNZ(mat) .EQ. 7, "GetNNZ: nnz given to Initiate")

CALL DEALLOCATE(mat)
END PROGRAM main
