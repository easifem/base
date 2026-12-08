!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetSubMatrix_ returns tsize, the number of entries of submat
!
! Description:
!   Regression test for issue #688. The 3x3 matrix below has 6 nonzero
!   entries.
!
!   | 1  0  2 |
!   | 0  3  0 |
!   | 4  5  6 |
!
!   With all columns, tsize is 6. With column 1 only, tsize is 2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSubMatrix_
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 4, 7], JA=[1, 3, 2, 1, 2, 3])

! Test 1: all columns, tsize is the number of entries of mat
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B) :: subIndices(6), tsize
  LOGICAL(LGT) :: selectCol(n)

  tsize = -1
  CALL GetSubMatrix_(obj=mat, cols=[1, 2, 3], submat=submat, &
                     subIndices=subIndices, selectCol=selectCol, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 6, "all columns: tsize = 6")
  CALL OK(ALL(subIndices .EQ. [1, 2, 3, 4, 5, 6]), &
          "all columns: subIndices")
  CALL DEALLOCATE(submat)
END BLOCK

! Test 2: column 1 only
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B) :: subIndices(6), tsize
  LOGICAL(LGT) :: selectCol(n)

  tsize = -1
  CALL GetSubMatrix_(obj=mat, cols=[1], submat=submat, &
                     subIndices=subIndices, selectCol=selectCol, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 2, "column 1: tsize = 2")
  CALL OK(ALL(subIndices(1:tsize) .EQ. [1, 4]), "column 1: subIndices")
  CALL DEALLOCATE(submat)
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
