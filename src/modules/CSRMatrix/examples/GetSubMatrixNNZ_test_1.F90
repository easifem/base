!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetSubMatrixNNZ counts the entries in the selected columns
!
! Description:
!   The 4x4 matrix below has 10 nonzero entries.
!
!   | 1  2  0  3  |
!   | 0  4  5  0  |
!   | 6  0  7  8  |
!   | 0  9  0  10 |
!
!   GetSubMatrixNNZ marks the selected columns in selectCol and counts
!   the nonzero entries in these columns. Columns 2 and 4 hold 6
!   entries. A repeated column is counted once. An empty column list
!   gives 0.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSubMatrixNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        1, 0, 6, 0, &
                        2, 4, 0, 9, &
                        0, 5, 7, 0, &
                        3, 0, 8, 10], DFP), [n, n])
!! the matrix, given column by column
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: columns 2 and 4
BLOCK
  LOGICAL(LGT) :: selectCol(n)
  INTEGER(I4B) :: ans

  CALL GetSubMatrixNNZ(obj=mat, cols=[2, 4], selectCol=selectCol, &
                       ans=ans)
  CALL OK(ans .EQ. 6, "cols 2 and 4: nnz")
  CALL OK(ALL(selectCol .EQV. [.FALSE., .TRUE., .FALSE., .TRUE.]), &
          "cols 2 and 4: selectCol")
END BLOCK

! Test 2: a repeated column is counted once
BLOCK
  LOGICAL(LGT) :: selectCol(n)
  INTEGER(I4B) :: ans

  CALL GetSubMatrixNNZ(obj=mat, cols=[4, 4], selectCol=selectCol, &
                       ans=ans)
  CALL OK(ans .EQ. 3, "repeated col 4: nnz")
  CALL OK(ALL(selectCol .EQV. [.FALSE., .FALSE., .FALSE., .TRUE.]), &
          "repeated col 4: selectCol")
END BLOCK

! Test 3: all columns give the nnz of the matrix
BLOCK
  LOGICAL(LGT) :: selectCol(n)
  INTEGER(I4B) :: ans

  CALL GetSubMatrixNNZ(obj=mat, cols=[1, 2, 3, 4], &
                       selectCol=selectCol, ans=ans)
  CALL OK(ans .EQ. 10, "all cols: nnz")
  CALL OK(ALL(selectCol), "all cols: selectCol")
END BLOCK

! Test 4: no columns; selectCol is reset from the earlier call
BLOCK
  LOGICAL(LGT) :: selectCol(n)
  INTEGER(I4B) :: ans, cols(0)

  selectCol = .TRUE.
  CALL GetSubMatrixNNZ(obj=mat, cols=cols, selectCol=selectCol, ans=ans)
  CALL OK(ans .EQ. 0, "no cols: nnz")
  CALL OK(.NOT. ANY(selectCol), "no cols: selectCol")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      IF (dense(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
