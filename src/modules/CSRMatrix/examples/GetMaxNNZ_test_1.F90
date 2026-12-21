!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetMaxNNZ of the rows and columns of a matrix
!
! The matrix is rectangular, and row 2 is empty.
!
! | 1 2 0 0 0 |
! | 0 0 0 0 0 |
! | 4 0 3 0 5 |
! | 0 0 6 0 0 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetMaxNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 3, 6, 7], JA=[1, 2, 3, 1, 5, 3], ncol=5)

! Test 1: row 3 has three entries, columns 1 and 3 have two
CALL OK(GetMaxNNZ(obj=mat, dims=1) .EQ. 3, "rows")
CALL OK(GetMaxNNZ(obj=mat, dims=2) .EQ. 2, "columns")
CALL DEALLOCATE (mat)

! Test 2: a full column
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], IA=[1, 2, 3, 4], &
              JA=[2, 2, 2], ncol=2)
CALL OK(GetMaxNNZ(obj=mat, dims=1) .EQ. 1, "full column: rows")
CALL OK(GetMaxNNZ(obj=mat, dims=2) .EQ. 3, "full column: columns")
CALL DEALLOCATE (mat)

! Test 3: no entries
CALL Initiate(obj=mat, ncol=3, nrow=3, nnz=0)
mat%csr%IA = 1
CALL OK(GetMaxNNZ(obj=mat, dims=1) .EQ. 0, "no entries: rows")
CALL OK(GetMaxNNZ(obj=mat, dims=2) .EQ. 0, "no entries: columns")
CALL DEALLOCATE (mat)
END PROGRAM main
