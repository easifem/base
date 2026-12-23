!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: ApplyPrecondition solves with the factors of all kinds
!
! Description:
!   1. Without dropping, the factors are exact. Then the solution must solve
!      the original system, also with the transposed matrix.
!   2. With dropping, the test makes the dense matrix M = L U P^T from the
!      factors, and checks M sol = rhs and M^T sol = rhs.
!   3. ILU0 of a symmetric matrix must be symmetric. The rows of MILU0 must
!      have the same sums as the rows of the matrix.
!   4. Wrong input must not change sol.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE CSRMatrix_Method, ONLY: ApplyPrecondition
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 6, n = nx * nx
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CHARACTER(5), PARAMETER :: names(7) = &
  ["ilut ", "ilutp", "ilud ", "iludp", "iluk ", "ilu0 ", "milu0"]

INTEGER(I4B) :: kinds(7), ii, kk, ierr
TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
REAL(DFP) :: rhs(n), rhs2(n), sol(n), sol2(n), dmat(n, n), M(n, n)

kinds = [TypePrecondOpt%ilut, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
         TypePrecondOpt%iludp, TypePrecondOpt%iluk, TypePrecondOpt%ilu0, &
         TypePrecondOpt%milu0]
DO ii = 1, n
  rhs(ii) = SIN(REAL(ii, DFP))
  rhs2(ii) = COS(3.0_DFP * ii)
END DO

! Test 1: exact factors, the grid matrix has a small diagonal
CALL GridMatrix(mat, nx, 0.5_DFP, 0.3_DFP, .FALSE.)
CALL GetDense(mat, dmat)
DO kk = 1, 5
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk), lfil=n, &
                       droptol=0.0_DFP, permtol=0.5_DFP, mbloc=n, &
                       ierr=ierr)
  CALL OK(ierr .EQ. 0, names(kk)//": exact factors")
  IF (kk .EQ. 2 .OR. kk .EQ. 4) THEN
    CALL OK(ANY(precond%IPERM(1:n) .NE. [(ii, ii=1, n)]), &
            names(kk)//": columns are swapped")
  END IF
  CALL CheckSolve(dmat, names(kk)//": exact")
END DO

! Test 2: incomplete factors
DO kk = 1, 7
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk), lfil=2, &
                       droptol=0.05_DFP, permtol=0.5_DFP, mbloc=n, &
                       ierr=ierr)
  CALL OK(ierr .EQ. 0, names(kk)//": incomplete factors")
  CALL GetProduct(precond, M)
  CALL OK(MAXVAL(ABS(M - dmat)) .GT. 1.0E-3_DFP, &
          names(kk)//": the factors are not exact")
  CALL CheckSolve(M, names(kk)//": incomplete")
END DO
CALL DEALLOCATE(mat)

! Test 3: symmetric matrix
CALL GridMatrix(mat, nx, 4.0_DFP, 0.0_DFP, .FALSE.)
CALL GetDense(mat, dmat)
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)
CALL ApplyPrecondition(precond, sol, rhs)
CALL ApplyPrecondition(precond, sol2, rhs2)
CALL OK(ABS(DOT_PRODUCT(rhs2, sol) - DOT_PRODUCT(rhs, sol2)) .LT. tol, &
        "ilu0 of a symmetric matrix is symmetric")
CALL OK(DOT_PRODUCT(rhs, sol) .GT. 0.0_DFP, "ilu0: positive")

CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%milu0)
CALL GetProduct(precond, M)
CALL OK(MAXVAL(ABS(SUM(M, 2) - SUM(dmat, 2))) .LT. tol, &
        "milu0 keeps the row sums")

! Test 4: wrong input, each call prints an error
sol = 7.0_DFP
CALL ApplyPrecondition(precond, sol, rhs(1:n - 1))
CALL OK(ALL(sol .EQ. 7.0_DFP), "wrong size of rhs")
CALL ApplyPrecondition(precond, sol(1:n - 1), rhs)
CALL OK(ALL(sol .EQ. 7.0_DFP), "wrong size of sol")
CALL DEALLOCATE(precond)
CALL ApplyPrecondition(precond, sol, rhs)
CALL OK(ALL(sol .EQ. 7.0_DFP), "precond is not ready")
CALL DEALLOCATE(mat)

CONTAINS

! check amat sol = rhs and amat^T sol = rhs. The residual is relative to the
! size of the terms, because sol is large for nearly singular factors
SUBROUTINE CheckSolve(amat, msg)
  REAL(DFP), INTENT(IN) :: amat(:, :)
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: rtol = 1.0E-13_DFP
  REAL(DFP) :: limit

  sol = 0.0_DFP
  CALL ApplyPrecondition(precond, sol, rhs)
  limit = rtol * (1.0_DFP + MAXVAL(ABS(amat)) * MAXVAL(ABS(sol)))
  CALL OK(MAXVAL(ABS(MATMUL(amat, sol) - rhs)) .LT. limit, msg//" solve")
  sol = 0.0_DFP
  CALL ApplyPrecondition(precond, sol, rhs, isTranspose=.TRUE.)
  limit = rtol * (1.0_DFP + MAXVAL(ABS(amat)) * MAXVAL(ABS(sol)))
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(amat), sol) - rhs)) .LT. limit, &
          msg//" transposed solve")
END SUBROUTINE CheckSolve

SUBROUTINE GetDense(obj, ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP), INTENT(OUT) :: ans(:, :)
  INTEGER(I4B) :: irow, jj

  ans = 0.0_DFP
  DO irow = 1, n
    DO jj = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
      ans(irow, obj%csr%JA(jj)) = obj%A(jj)
    END DO
  END DO
END SUBROUTINE GetDense

! M = L U P^T. Column j of L U is column IPERM(j) of M
SUBROUTINE GetProduct(obj, ans)
  TYPE(CSRPrecondition_), INTENT(IN) :: obj
  REAL(DFP), INTENT(OUT) :: ans(:, :)
  REAL(DFP) :: L(n, n), U(n, n)
  INTEGER(I4B) :: irow, jj

  L = 0.0_DFP
  U = 0.0_DFP
  DO irow = 1, n
    L(irow, irow) = 1.0_DFP
    U(irow, irow) = 1.0_DFP / obj%A(irow)
    DO jj = obj%JA(irow), obj%JU(irow) - 1
      L(irow, obj%JA(jj)) = obj%A(jj)
    END DO
    DO jj = obj%JU(irow), obj%JA(irow + 1) - 1
      U(irow, obj%JA(jj)) = obj%A(jj)
    END DO
  END DO
  U = MATMUL(L, U)
  ans = U
  IF (ALLOCATED(obj%IPERM)) ans(:, obj%IPERM(1:n)) = U
END SUBROUTINE GetProduct

! Five-point matrix on an nx by nx grid: diagonal d, west and south
! neighbours -1 - c, east and north neighbours -1 + c.
! With isReverse the columns of each row are in decreasing order.
SUBROUTINE GridMatrix(obj, nx, d, c, isReverse)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: nx
  REAL(DFP), INTENT(IN) :: d, c
  LOGICAL(LGT), INTENT(IN) :: isReverse

  INTEGER(I4B) :: ii, jj, irow, kk, mm, nnz, nrow, cols(5)
  REAL(DFP) :: vals(5)
  LOGICAL(LGT) :: isok(5)
  INTEGER(I4B), ALLOCATABLE :: IA(:), JA(:)
  REAL(DFP), ALLOCATABLE :: A(:)

  nrow = nx * nx
  ALLOCATE (IA(nrow + 1), JA(5 * nrow), A(5 * nrow))
  vals = [-1.0_DFP - c, -1.0_DFP - c, d, -1.0_DFP + c, -1.0_DFP + c]
  nnz = 0
  IA(1) = 1
  DO jj = 1, nx
    DO ii = 1, nx
      irow = (jj - 1) * nx + ii
      cols = [irow - nx, irow - 1, irow, irow + 1, irow + nx]
      isok = [jj .GT. 1, ii .GT. 1, .TRUE., ii .LT. nx, jj .LT. nx]
      colLoop: DO kk = 1, 5
        mm = MERGE(6 - kk, kk, isReverse)
        IF (.NOT. isok(mm)) CYCLE colLoop
        nnz = nnz + 1
        JA(nnz) = cols(mm)
        A(nnz) = vals(mm)
      END DO colLoop
      IA(irow + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE GridMatrix

END PROGRAM main
