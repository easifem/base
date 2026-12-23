!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Jacobi and SSOR with a positive diagonal
!
! Description:
!   The matrix is symmetric and indefinite. Its diagonal has a positive, a
!   negative and a zero entry, and one entry is not stored. With isPositive,
!   the diagonal of Jacobi must agree with the values from the formula. For
!   SSOR, M must be symmetric and positive definite. A zero row must still
!   give an error code. The default must not change.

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

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! rows (4, 1, 2, 0), (1, -5, 0, 3), (2, 0, 0, 1), (0, 3, 1, -)
REAL(DFP), PARAMETER :: d(n) = [4.0_DFP, 5.0_DFP, 1.0_DFP, 1.8_DFP]
!! 4, 5, 2**2 / 4 and 3**2 / 5. Row 3 is zero for row 4, and the reverse
TYPE(CSRMatrix_) :: mat, zeroRow
TYPE(CSRPrecondition_) :: precond
REAL(DFP) :: Minv(n, n), e(n), x(n)
INTEGER(I4B) :: ii, ierr
LOGICAL(LGT) :: isok

CALL Initiate(obj=mat, IA=[1, 4, 7, 10, 12], &
              JA=[1, 2, 3, 1, 2, 4, 1, 3, 4, 2, 3], &
              A=[4.0_DFP, 1.0_DFP, 2.0_DFP, 1.0_DFP, -5.0_DFP, 3.0_DFP, &
                 2.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP])

! Test 1: Jacobi
CALL SetPrecondition(obj=mat, precond=precond, isPositive=.TRUE., &
                     name=TypePrecondOpt%jacobi, ierr=ierr)
CALL OK(ierr .EQ. 0, "jacobi: ierr")
CALL OK(ALL(ABS(precond%A(1:n) * d - 1.0_DFP) .LT. tol), "jacobi: diagonal")

! Test 2: SSOR. The inverse of M is symmetric positive definite if M is
CALL SetPrecondition(obj=mat, precond=precond, isPositive=.TRUE., &
                     name=TypePrecondOpt%ssor, omega=1.5_DFP, ierr=ierr)
CALL OK(ierr .EQ. 0, "ssor: ierr")
DO ii = 1, n
  e = 0.0_DFP
  e(ii) = 1.0_DFP
  CALL ApplyPrecondition(precond=precond, sol=Minv(:, ii), rhs=e)
END DO
CALL OK(MAXVAL(ABS(Minv - TRANSPOSE(Minv))) .LT. tol, "ssor: symmetric")
isok = .TRUE.
DO ii = 1, 100
  CALL RANDOM_NUMBER(x)
  x = x - 0.5_DFP
  isok = isok .AND. DOT_PRODUCT(x, MATMUL(Minv, x)) .GT. 0.0_DFP
END DO
CALL OK(isok, "ssor: positive definite")

! Test 3: the default needs a nonzero diagonal
CALL SetPrecondition(obj=mat, precond=precond, ierr=ierr, &
                     name=TypePrecondOpt%jacobi)
CALL OK(ierr .EQ. 3, "default: zero diagonal in row 3")
CALL SetPrecondition(obj=mat, precond=precond, isPositive=.FALSE., &
                     name=TypePrecondOpt%ssor, ierr=ierr)
CALL OK(ierr .EQ. 3, "isPositive is false: zero diagonal in row 3")

! Test 4: row 2 is zero
CALL Initiate(obj=zeroRow, IA=[1, 2, 3], JA=[1, 2], A=[1.0_DFP, 0.0_DFP])
CALL SetPrecondition(obj=zeroRow, precond=precond, isPositive=.TRUE., &
                     name=TypePrecondOpt%jacobi, ierr=ierr)
CALL OK(ierr .EQ. 2 .AND. .NOT. precond%isInitiated, "zero row")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)
CALL DEALLOCATE(zeroRow)

END PROGRAM main
