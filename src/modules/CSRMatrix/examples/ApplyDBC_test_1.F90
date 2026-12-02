!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ApplyDBC on a small square CSR matrix
!
! Description:
!   The rows and the columns of the Dirichlet degrees of freedom are
!   set to zero, and their diagonal entries are set to one. The matrix
!   is checked against the expected dense matrix. The first call finds
!   the diagonal entries (isDiagStored is .FALSE.); the second call
!   uses the stored diagonal. An empty list leaves the matrix unchanged.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ApplyDBC
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        4, 1, 0, 3, &
                        1, 5, 2, 0, &
                        0, 3, 6, 1, &
                        2, 0, 1, 7], DFP), [n, n])
!! non-symmetric matrix with a full diagonal, given column by column
INTEGER(I4B), PARAMETER :: dbc(2) = [2, 4]
!! Dirichlet degrees of freedom

! Test 1: rows and columns of dbc are zero, their diagonal is one
CALL FirstCall()

! Test 2: second call with the stored diagonal (isDiagStored)
CALL StoredDiagonal()

! Test 3: an empty list leaves the matrix unchanged
CALL EmptyList()

CONTAINS

! Test 1: rows and columns of dbc are zero, their diagonal is one
SUBROUTINE FirstCall()
  TYPE(CSRMatrix_) :: mat
  INTEGER(I4B) :: nnz0

  CALL InitiateCSR(mat, Ad)
  nnz0 = SIZE(mat%A)
  CALL OK(.NOT. mat%csr%isDiagStored, "first call: diagonal not stored")

  CALL ApplyDBC(obj=mat, dbcptrs=dbc)

  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected(Ad, dbc))) .LT. tol, &
          "first call: matrix after ApplyDBC")
  CALL OK(SIZE(mat%A) .EQ. nnz0, "first call: pattern is not changed")
  CALL OK(mat%csr%isDiagStored, "first call: diagonal is stored")

  CALL DEALLOCATE(mat)
END SUBROUTINE FirstCall

! Test 2: second call with the stored diagonal (isDiagStored)
SUBROUTINE StoredDiagonal()
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad)

  ! the first call stores the diagonal positions
  CALL ApplyDBC(obj=mat, dbcptrs=[3])
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected(Ad, [3]))) .LT. tol, &
          "stored diagonal: first call")

  ! new values, the same pattern; the stored diagonal is used
  CALL SetValues(mat, Ad)
  CALL ApplyDBC(obj=mat, dbcptrs=dbc)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Expected(Ad, dbc))) .LT. tol, &
          "stored diagonal: second call")

  CALL DEALLOCATE(mat)
END SUBROUTINE StoredDiagonal

! Test 3: an empty list leaves the matrix unchanged
SUBROUTINE EmptyList()
  TYPE(CSRMatrix_) :: mat
  INTEGER(I4B) :: none(0)

  CALL InitiateCSR(mat, Ad)
  CALL ApplyDBC(obj=mat, dbcptrs=none)
  CALL OK(MAXVAL(ABS(ToDense(mat) - Ad)) .LT. tol, &
          "empty list: matrix is unchanged")

  CALL DEALLOCATE(mat)
END SUBROUTINE EmptyList

! Dense matrix with the rows and columns of dbc set to zero and
! their diagonal entries set to one
FUNCTION Expected(Bd, ids) RESULT(ans)
  REAL(DFP), INTENT(IN) :: Bd(:, :)
  INTEGER(I4B), INTENT(IN) :: ids(:)
  REAL(DFP) :: ans(SIZE(Bd, 1), SIZE(Bd, 2))

  INTEGER(I4B) :: ii

  ans = Bd
  DO ii = 1, SIZE(ids)
    ans(ids(ii), :) = 0.0_DFP
    ans(:, ids(ii)) = 0.0_DFP
  END DO
  DO ii = 1, SIZE(ids)
    ans(ids(ii), ids(ii)) = 1.0_DFP
  END DO
END FUNCTION Expected

! Dense copy of a CSR matrix
FUNCTION ToDense(mat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, n
    DO kk = mat%csr%IA(ii), mat%csr%IA(ii + 1) - 1
      ans(ii, mat%csr%JA(kk)) = mat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(mat, Bd)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: Bd(:, :)

  REAL(DFP) :: A(SIZE(Bd))
  INTEGER(I4B) :: IA(SIZE(Bd, 1) + 1), JA(SIZE(Bd)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(Bd, 1)
    DO jj = 1, SIZE(Bd, 2)
      IF (Bd(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = Bd(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

! New values of the nonzero entries, the pattern is not changed
SUBROUTINE SetValues(mat, Bd)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: Bd(:, :)

  INTEGER(I4B) :: ii, kk

  DO ii = 1, SIZE(Bd, 1)
    DO kk = mat%csr%IA(ii), mat%csr%IA(ii + 1) - 1
      mat%A(kk) = Bd(ii, mat%csr%JA(kk))
    END DO
  END DO
END SUBROUTINE SetValues

END PROGRAM main
