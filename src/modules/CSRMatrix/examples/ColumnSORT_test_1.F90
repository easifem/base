!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ColumnSORT sorts the column indices inside each row
!
! Description:
!   Initiate already sorts the entries, so the test reverses the
!   entries of row 2 by hand. ColumnSORT must put the column indices
!   back in increasing order and move the values with them. With
!   isValues = .FALSE. only the column indices are sorted.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: ColumnSORT
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE([ &
                        1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, &
                        0.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP, &
                        9.0_DFP, 0.0_DFP, 0.0_DFP, 10.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix given row by row

! Test 1: column indices and values are sorted (default isValues)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL InitiateCSR(mat, Ad)
  CALL ReverseRow2(mat)
  CALL ColumnSORT(mat)
  ! row 2 holds entries 3:5, columns 1, 2, 3
  CALL OK(ALL(mat%csr%JA(3:5) .EQ. [1, 2, 3]), "ColumnSORT: JA of row 2")
  CALL OK(MAXVAL(ABS(mat%A(3:5) - [3.0_DFP, 4.0_DFP, 5.0_DFP])) &
          .LT. tol, "ColumnSORT: A of row 2")
  CALL OK(mat%csr%isSorted, "ColumnSORT: isSorted")
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "ColumnSORT: matrix unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: isValues = .FALSE., only the column indices are sorted
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad)
  CALL ReverseRow2(mat)
  CALL ColumnSORT(mat, isValues=.FALSE._LGT)
  CALL OK(ALL(mat%csr%JA(3:5) .EQ. [1, 2, 3]), &
          "ColumnSORT isValues=F: JA of row 2")
  CALL OK(MAXVAL(ABS(mat%A(3:5) - [5.0_DFP, 4.0_DFP, 3.0_DFP])) &
          .LT. tol, "ColumnSORT isValues=F: A not touched")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! Reverse the order of the entries of row 2 (entries 3:5)
SUBROUTINE ReverseRow2(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  obj%csr%JA(3:5) = obj%csr%JA(5:3:-1)
  obj%A(3:5) = obj%A(5:3:-1)
  obj%csr%isSorted = .FALSE.
END SUBROUTINE ReverseRow2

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
