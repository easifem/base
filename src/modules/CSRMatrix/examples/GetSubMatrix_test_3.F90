!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetSubMatrix returns a submatrix with its flags set
!
! Description:
!   Regression test for issue #974. The 3x3 matrix below has 6 nonzero
!   entries and is marked "SYM".
!
!   | 1  0  2 |
!   | 0  3  0 |
!   | 4  5  6 |
!
!   The submatrix must have its sparsity locked and isSorted copied
!   from the parent. With all columns it keeps matrixProp "SYM"; with
!   column 1 only it is "UNSYM".

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSubMatrix
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 4, 7], JA=[1, 3, 2, 1, 2, 3])
mat%matrixProp = "SYM"

! Test 1: all columns
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B), ALLOCATABLE :: subIndices(:)

  CALL GetSubMatrix(obj=mat, cols=[1, 2, 3], submat=submat, &
                    subIndices=subIndices)
  CALL OK(submat%csr%isSparsityLock, "all columns: isSparsityLock")
  CALL OK(submat%csr%isSorted .EQV. mat%csr%isSorted, &
          "all columns: isSorted copied")
  CALL OK(TRIM(submat%matrixProp) .EQ. "SYM", &
          "all columns: matrixProp = SYM")
  CALL DEALLOCATE(submat)
END BLOCK

! Test 2: column 1 only
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B), ALLOCATABLE :: subIndices(:)

  CALL GetSubMatrix(obj=mat, cols=[1], submat=submat, &
                    subIndices=subIndices)
  CALL OK(submat%csr%isSparsityLock, "column 1: isSparsityLock")
  CALL OK(submat%csr%isSorted .EQV. mat%csr%isSorted, &
          "column 1: isSorted copied")
  CALL OK(TRIM(submat%matrixProp) .EQ. "UNSYM", &
          "column 1: matrixProp = UNSYM")
  CALL DEALLOCATE(submat)
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
