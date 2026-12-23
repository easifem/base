!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: SetPrecondition with Jacobi and SSOR
!
! Description:
!   The matrix is small, nonsymmetric and has unsorted columns. The factors
!   L U of Jacobi and SSOR, as dense matrices, must agree with the formulas
!   of the two methods. ApplyPrecondition must solve with this matrix and
!   with its transpose. SSOR of a symmetric matrix must be symmetric. Wrong
!   input must give the documented value of ierr.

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
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 5
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: omegas(3) = [0.5_DFP, 1.0_DFP, 1.7_DFP]
REAL(DFP), PARAMETER :: nonsym(n, n) = RESHAPE(REAL([ &
                        4, 1, 0, 0, 3, &
                        2, -5, 1, 0, 0, &
                        0, 2, 8, 1, 0, &
                        0, 0, 1, 6, 2, &
                        1, 0, 0, 1, 10], DFP), [n, n])
!! nonsymmetric matrix, given column by column. One diagonal is negative

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
REAL(DFP) :: dense(n, n), expected(n, n), M(n, n), sym(n, n)
INTEGER(I4B) :: ii, ierr

CALL InitiateCSR(mat, nonsym)

! Test 1: Jacobi
CALL SetPrecondition(obj=mat, precond=precond, ierr=ierr, &
                     name=TypePrecondOpt%jacobi)
CALL OK(ierr .EQ. 0 .AND. precond%isInitiated, "jacobi: ready")
CALL OK(precond%nnz .EQ. n + 1 .AND. SIZE(precond%A) .EQ. n + 1, &
        "jacobi: only the diagonal is stored")
expected = 0.0_DFP
DO ii = 1, n
  expected(ii, ii) = nonsym(ii, ii)
END DO
CALL CheckFactors("jacobi")

! Test 2: SSOR
DO ii = 1, SIZE(omegas)
  CALL SetPrecondition(obj=mat, precond=precond, ierr=ierr, &
                       name=TypePrecondOpt%ssor, omega=omegas(ii))
  CALL OK(ierr .EQ. 0 .AND. precond%omega .EQ. omegas(ii), "ssor: ready")
  CALL OK(precond%nnz .EQ. COUNT(nonsym .NE. 0.0_DFP) + 1, "ssor: nnz")
  expected = SSOR(nonsym, omegas(ii))
  CALL CheckFactors("ssor")
END DO

! Test 3: the default omega is 1
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ssor)
CALL OK(precond%omega .EQ. 1.0_DFP, "ssor: default omega")

! Test 4: a symmetric matrix
sym = nonsym + TRANSPOSE(nonsym)
CALL DEALLOCATE(mat)
CALL InitiateCSR(mat, sym)
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ssor, &
                     omega=1.3_DFP)
M = GetProduct(precond)
CALL OK(MAXVAL(ABS(M - TRANSPOSE(M))) .LT. tol, "ssor: M is symmetric")

! Test 5: wrong omega. Jacobi does not use omega
CALL SetPrecondition(mat, precond, TypePrecondOpt%ssor, omega=0.0_DFP, &
                     ierr=ierr)
CALL OK(ierr .EQ. -4 .AND. .NOT. precond%isInitiated, "ssor: omega is 0")
CALL SetPrecondition(mat, precond, TypePrecondOpt%ssor, omega=2.0_DFP, &
                     ierr=ierr)
CALL OK(ierr .EQ. -4 .AND. .NOT. precond%isInitiated, "ssor: omega is 2")
CALL SetPrecondition(mat, precond, TypePrecondOpt%jacobi, omega=2.0_DFP, &
                     ierr=ierr)
CALL OK(ierr .EQ. 0, "jacobi: omega has no effect")

! Test 6: no diagonal entry in row 3
dense = nonsym
dense(3, 3) = 0.0_DFP
CALL DEALLOCATE(mat)
CALL InitiateCSR(mat, dense)
CALL SetPrecondition(mat, precond, TypePrecondOpt%jacobi, ierr=ierr)
CALL OK(ierr .EQ. 3 .AND. .NOT. ALLOCATED(precond%A), "jacobi: no diagonal")
CALL SetPrecondition(mat, precond, TypePrecondOpt%ssor, ierr=ierr)
CALL OK(ierr .EQ. 3 .AND. .NOT. ALLOCATED(precond%A), "ssor: no diagonal")

! Test 7: a wrong column number
mat%csr%JA(2) = n + 1
CALL SetPrecondition(mat, precond, TypePrecondOpt%ssor, ierr=ierr)
CALL OK(ierr .EQ. -1, "ssor: wrong column number")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! compare precond with the matrix expected
SUBROUTINE CheckFactors(name)
  CHARACTER(*), INTENT(IN) :: name

  REAL(DFP) :: x(n), y(n)
  INTEGER(I4B) :: jj

  M = GetProduct(precond)
  CALL OK(MAXVAL(ABS(M - expected)) .LT. tol, name//": L U")

  x = [(REAL(jj, DFP), jj=1, n)]
  CALL ApplyPrecondition(precond=precond, sol=y, rhs=MATMUL(expected, x))
  CALL OK(MAXVAL(ABS(x - y)) .LT. tol, name//": solve")

  CALL ApplyPrecondition(precond=precond, sol=y, isTranspose=.TRUE., &
                         rhs=MATMUL(TRANSPOSE(expected), x))
  CALL OK(MAXVAL(ABS(x - y)) .LT. tol, name//": transposed solve")
END SUBROUTINE CheckFactors

! SSOR matrix from its formula
FUNCTION SSOR(A, omega) RESULT(ans)
  REAL(DFP), INTENT(IN) :: A(n, n), omega
  REAL(DFP) :: ans(n, n)

  REAL(DFP) :: lower(n, n), upper(n, n), dinv(n, n)
  INTEGER(I4B) :: i, j

  dinv = 0.0_DFP
  DO j = 1, n
    DO i = 1, n
      lower(i, j) = MERGE(omega * A(i, j), 0.0_DFP, i .GT. j)
      upper(i, j) = MERGE(omega * A(i, j), 0.0_DFP, i .LT. j)
    END DO
    lower(j, j) = A(j, j)
    upper(j, j) = A(j, j)
    dinv(j, j) = 1.0_DFP / A(j, j)
  END DO
  ans = MATMUL(lower, MATMUL(dinv, upper)) / (omega * (2.0_DFP - omega))
END FUNCTION SSOR

! dense product of the factors L and U
FUNCTION GetProduct(obj) RESULT(ans)
  TYPE(CSRPrecondition_), INTENT(IN) :: obj
  REAL(DFP) :: ans(n, n)

  REAL(DFP) :: L(n, n), U(n, n)
  INTEGER(I4B) :: i, k

  L = 0.0_DFP
  U = 0.0_DFP
  DO i = 1, n
    L(i, i) = 1.0_DFP
    U(i, i) = 1.0_DFP / obj%A(i)
    DO k = obj%JA(i), obj%JU(i) - 1
      L(i, obj%JA(k)) = obj%A(k)
    END DO
    DO k = obj%JU(i), obj%JA(i + 1) - 1
      U(i, obj%JA(k)) = obj%A(k)
    END DO
  END DO
  ans = MATMUL(L, U)
END FUNCTION GetProduct

! CSR matrix with the nonzero entries of a dense matrix. The columns of each
! row are in the wrong order.
SUBROUTINE InitiateCSR(obj, A)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: A(n, n)

  REAL(DFP) :: val(n * n)
  INTEGER(I4B) :: IA(n + 1), JA(n * n), i, j, nnz

  nnz = 0
  IA(1) = 1
  DO i = 1, n
    DO j = n, 1, -1
      IF (A(i, j) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        val(nnz) = A(i, j)
        JA(nnz) = j
      END IF
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=val(1:nnz), IA=IA, JA=JA(1:nnz))
  ! Initiate sorts the columns, so set the unsorted arrays again
  obj%A = val(1:nnz)
  obj%csr%JA = JA(1:nnz)
END SUBROUTINE InitiateCSR

END PROGRAM main
