!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetSubMatrix copies new values of obj into an existing submat
!
! Description:
!   The 4x4 matrix below has 10 nonzero entries.
!
!   | 1  2  0  3  |
!   | 0  4  5  0  |
!   | 6  0  7  8  |
!   | 0  9  0  10 |
!
!   GetSubMatrix(obj, cols, submat, subIndices) builds submat from
!   columns 2 and 4. Then the values of obj change, and
!   GetSubMatrix(obj, subIndices, submat) copies the new values into
!   submat. The pattern of submat does not change. The same call
!   through the generic GetSubMatrix_ gives the same result.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSubMatrix
USE CSRMatrix_Method, ONLY: GetSubMatrix_
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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
REAL(DFP), PARAMETER :: subA(6) = [2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                   8.0_DFP, 9.0_DFP, 10.0_DFP]
!! values of the entries in columns 2 and 4
TYPE(CSRMatrix_) :: mat, submat
INTEGER(I4B), ALLOCATABLE :: subIndices(:)

CALL InitiateCSR(mat, Ad)
CALL GetSubMatrix(obj=mat, cols=[2, 4], submat=submat, &
                  subIndices=subIndices)

! Test 1: new values through GetSubMatrix
BLOCK
  mat%A = 10.0_DFP * mat%A
  CALL GetSubMatrix(obj=mat, subIndices=subIndices, submat=submat)

  CALL OK(MAXVAL(ABS(submat%A - 10.0_DFP * subA)) .LT. tol, &
          "GetSubMatrix: new values")
  CALL OK(ALL(submat%csr%IA .EQ. [1, 3, 4, 5, 7]), &
          "GetSubMatrix: IA is not changed")
  CALL OK(ALL(submat%csr%JA .EQ. [2, 4, 2, 4, 2, 4]), &
          "GetSubMatrix: JA is not changed")
END BLOCK

! Test 2: new values through GetSubMatrix_
BLOCK
  mat%A = -1.0_DFP * mat%A
  CALL GetSubMatrix_(obj=mat, subIndices=subIndices, submat=submat)

  CALL OK(MAXVAL(ABS(submat%A + 10.0_DFP * subA)) .LT. tol, &
          "GetSubMatrix_: new values")
END BLOCK

CALL DEALLOCATE(submat)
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
