!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetSubMatrix_ builds the submatrix in caller-owned work arrays
!
! Description:
!   The 4x4 matrix below has 10 nonzero entries.
!
!   | 1  2  0  3  |
!   | 0  4  5  0  |
!   | 6  0  7  8  |
!   | 0  9  0  10 |
!
!   GetSubMatrix_(obj, cols, submat, subIndices, selectCol, tsize)
!   copies the entries in columns 2 and 4 into submat. The caller
!   allocates subIndices and selectCol; they are larger than needed
!   here. tsize is the number of entries written to subIndices.
!
!   The tsize check fails until obj_GetSubMatrix_1 sets tsize.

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

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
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
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B) :: subIndices(10), tsize
  LOGICAL(LGT) :: selectCol(n)

  subIndices = 0
  tsize = -1
  CALL GetSubMatrix_(obj=mat, cols=[2, 4], submat=submat, &
                     subIndices=subIndices, selectCol=selectCol, &
                     tsize=tsize)

  CALL OK(tsize .EQ. 6, "cols 2 and 4: tsize")
  CALL OK(ALL(subIndices(1:6) .EQ. [2, 3, 4, 8, 9, 10]), &
          "cols 2 and 4: subIndices")
  CALL OK(ALL(selectCol .EQV. [.FALSE., .TRUE., .FALSE., .TRUE.]), &
          "cols 2 and 4: selectCol")
  CALL OK(submat%csr%nnz .EQ. 6, "cols 2 and 4: nnz")
  CALL OK(ALL(submat%csr%IA .EQ. [1, 3, 4, 5, 7]), "cols 2 and 4: IA")
  CALL OK(ALL(submat%csr%JA .EQ. [2, 4, 2, 4, 2, 4]), "cols 2 and 4: JA")
  CALL OK(MAXVAL(ABS(submat%A - [2.0_DFP, 3.0_DFP, 4.0_DFP, 8.0_DFP, &
                                 9.0_DFP, 10.0_DFP])) .LT. tol, &
          "cols 2 and 4: A")

  CALL DEALLOCATE(submat)
END BLOCK

! Test 2: column 1 only, with the same work arrays reused
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B) :: subIndices(10), tsize
  LOGICAL(LGT) :: selectCol(n)

  selectCol = .TRUE.
  tsize = -1
  CALL GetSubMatrix_(obj=mat, cols=[1], submat=submat, &
                     subIndices=subIndices, selectCol=selectCol, &
                     tsize=tsize)

  CALL OK(tsize .EQ. 2, "col 1: tsize")
  CALL OK(ALL(subIndices(1:2) .EQ. [1, 6]), "col 1: subIndices")
  CALL OK(ALL(submat%csr%IA .EQ. [1, 2, 2, 3, 3]), "col 1: IA")
  CALL OK(ALL(submat%csr%JA .EQ. [1, 1]), "col 1: JA")
  CALL OK(MAXVAL(ABS(submat%A - [1.0_DFP, 6.0_DFP])) .LT. tol, &
          "col 1: A")

  CALL DEALLOCATE(submat)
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
