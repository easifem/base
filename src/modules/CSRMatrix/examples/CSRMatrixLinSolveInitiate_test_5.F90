!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: CSRMatrixLinSolveInitiate gives ipar and fpar 16 entries
!
! Description:
!   Regression test of issue 981. SPARSKIT declares ipar(16) and
!   fpar(16). Before the fix, CSRMatrixLinSolveInitiate allocated 13
!   entries, and it reused allocated arrays of any size. Now it
!   allocates 16 entries, and it reallocates shorter arrays. Longer
!   arrays keep their size. ipar is set to zero first, so values of an
!   earlier solve do not stay. The matrix is tridiag(-1, 2, -1) of
!   size 10, and b = A x with a known x.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_CG
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n), x(n), b(n)
INTEGER(I4B) :: ii

CALL TriDiag(mat, Ad)
x = [(REAL(ii, DFP), ii=1, n)]
b = MATMUL(Ad, x)

! Test 1: unallocated ipar and fpar get 16 entries
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL OK(SIZE(ipar) .EQ. 16, "new: SIZE(ipar) is 16")
  CALL OK(SIZE(fpar) .EQ. 16, "new: SIZE(fpar) is 16")
END BLOCK

! Test 2: short ipar and fpar are reallocated, CG finds x
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: sol(n)

  ALLOCATE (ipar(5), fpar(5))
  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg)
  CALL OK(SIZE(ipar) .EQ. 16, "short: SIZE(ipar) is 16")
  CALL OK(SIZE(fpar) .EQ. 16, "short: SIZE(fpar) is 16")
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)
  CALL OK(ipar(1) .EQ. 0, "short: CG converged")
  CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "short: CG finds x")
END BLOCK

! Test 3: longer arrays keep their size, ipar is cleared
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  ALLOCATE (ipar(20), fpar(20))
  ipar = 99
  fpar = 99.0_DFP
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL OK(SIZE(ipar) .EQ. 20, "long: SIZE(ipar) is 20")
  CALL OK(SIZE(fpar) .EQ. 20, "long: SIZE(fpar) is 20")
  CALL OK(ALL(ipar(7:20) .EQ. 0), "long: old ipar values cleared")
  CALL OK(ALL(fpar(3:20) .EQ. 0.0_DFP), "long: old fpar values cleared")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! tridiag(-1, 2, -1) as CSRMatrix_ and as a dense matrix
SUBROUTINE TriDiag(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

  dense = 0.0_DFP
  DO i = 1, SIZE(dense, 1)
    dense(i, i) = 2.0_DFP
    IF (i .GT. 1) dense(i, i - 1) = -1.0_DFP
    IF (i .LT. SIZE(dense, 1)) dense(i, i + 1) = -1.0_DFP
  END DO

  nnz = 0
  IA(1) = 1
  DO i = 1, SIZE(dense, 1)
    DO j = 1, SIZE(dense, 2)
      IF (dense(i, j) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(i, j)
        JA(nnz) = j
      END IF
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE TriDiag

END PROGRAM main
