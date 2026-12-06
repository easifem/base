!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Permute sorts the rows and updates idiag
!
! Description:
!   A 4 by 4 matrix with stored diagonal positions is permuted with
!   rowPERM = [2, 3, 4, 1] and colPERM = [4, 3, 2, 1], and then with
!   the symmetric permutation [4, 3, 2, 1]. The rows of each result
!   must be sorted, and idiag must point to the new diagonal entries.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDiagonal
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Permute
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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
INTEGER(I4B), PARAMETER :: rowPerm(n) = [2, 3, 4, 1]
INTEGER(I4B), PARAMETER :: colPerm(n) = [4, 3, 2, 1]
TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: diag(:)

CALL InitiateCSR(mat, Ad)
CALL GetDiagonal(obj=mat, diag=diag)

! Test 1: rowPERM and colPERM
BLOCK
  TYPE(CSRMatrix_) :: matOut

  matOut = Permute(obj=mat, rowPERM=rowPerm, colPERM=colPerm)
  CALL OK(IsSorted(matOut), "Permute row and col: rows sorted")
  CALL GetDiagonal(obj=matOut, diag=diag)
  CALL OK(MAXVAL(ABS(diag - ExpectedDiag(rowPerm, colPerm))) .LT. tol, &
          "Permute row and col: diagonal")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 2: symmetric permutation
BLOCK
  TYPE(CSRMatrix_) :: matOut

  matOut = Permute(obj=mat, colPERM=colPerm, symPERM=.TRUE.)
  CALL OK(IsSorted(matOut), "Permute symmetric: rows sorted")
  CALL GetDiagonal(obj=matOut, diag=diag)
  CALL OK(MAXVAL(ABS(diag - ExpectedDiag(colPerm, colPerm))) .LT. tol, &
          "Permute symmetric: diagonal")
  CALL DEALLOCATE(matOut)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Diagonal of Ad after entry (i,j) moves to (rp(i), cp(j))
FUNCTION ExpectedDiag(rp, cp) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: rp(n), cp(n)
  REAL(DFP) :: ans(n)

  REAL(DFP) :: dense(n, n)
  INTEGER(I4B) :: irow, jcol

  DO irow = 1, n
    DO jcol = 1, n
      dense(rp(irow), cp(jcol)) = Ad(irow, jcol)
    END DO
  END DO
  ans = [(dense(irow, irow), irow=1, n)]
END FUNCTION ExpectedDiag

! True if isSorted is set and the columns of each row increase
FUNCTION IsSorted(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  LOGICAL :: ans

  INTEGER(I4B) :: irow, pos

  ans = obj%csr%isSorted
  DO irow = 1, obj%csr%nrow
    DO pos = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 2
      IF (obj%csr%JA(pos) .GE. obj%csr%JA(pos + 1)) ans = .FALSE.
    END DO
  END DO
END FUNCTION IsSorted

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), irow, jcol, nnz

  nnz = 0
  IA(1) = 1
  DO irow = 1, SIZE(dense, 1)
    DO jcol = 1, SIZE(dense, 2)
      IF (dense(irow, jcol) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(irow, jcol)
        JA(nnz) = jcol
      END IF
    END DO
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
