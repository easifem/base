!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Use the solver with a sparse matrix
!
! The matrix is that of tutorial 1, now stored in a CSRMatrix_. The program
! finds its four largest eigenvalues in two ways:
!
! 1. With Solve, and a procedure that calls MatVec of CSRMatrix_.
! 2. With SymLargestEigen of CSRMatrix_, which does all steps in one call.
!
! Use the second way if it fits the problem. SymSmallestEigen does the same
! for the smallest eigenvalues, with the shift-invert mode. It needs base
! with SuperLU.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: SymLanczos_
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: CSR_DEALLOCATE => DEALLOCATE
USE CSRMatrix_Method, ONLY: CSR_Initiate => Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SIZE
USE CSRMatrix_Method, ONLY: SymLargestEigen
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 100 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted eigenvalues
TYPE(CSRMatrix_) :: mat
TYPE(SymLanczos_) :: solver
REAL(DFP) :: d(nev), z(n, nev)
INTEGER(I4B) :: info

CALL Display("## Step 1: store the matrix")

CALL SetMatrix()
CALL Display(val=SIZE(mat, 1), msg="number of rows = ")

CALL Display("## Step 2: Solve with MatVec")

CALL Initiate(solver, n, nev, which="LA")
CALL Solve(solver, applyA=ApplyMat)
CALL GetEigenPairs(solver, d, z, info=info)
CALL Display(val=solver%info, msg="info = ")
CALL Display(val=d, msg="eigenvalues", orient="row", full=.TRUE.)

CALL Display("## Step 3: SymLargestEigen")

CALL SymLargestEigen(mat, d, z, which="LA", info=info)
CALL Display(val=info, msg="info = ")
CALL Display(val=d, msg="eigenvalues", orient="row", full=.TRUE.)

CALL CSR_DEALLOCATE(mat)

CONTAINS

! y = A x
SUBROUTINE ApplyMat(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  CALL MatVec(obj=mat, x=x, y=y)
END SUBROUTINE ApplyMat

! Store the matrix row by row
SUBROUTINE SetMatrix()
  REAL(DFP) :: a(3 * n)
  INTEGER(I4B) :: ia(n + 1), ja(3 * n), i, j, nnz
  nnz = 0
  ia(1) = 1
  DO i = 1, n
    DO j = MAX(i - 1, 1), MIN(i + 1, n)
      nnz = nnz + 1
      ja(nnz) = j
      a(nnz) = MERGE(2.0_DFP, -1.0_DFP, i .EQ. j)
    END DO
    ia(i + 1) = nnz + 1
  END DO
  CALL CSR_Initiate(obj=mat, A=a(1:nnz), IA=ia, JA=ja(1:nnz))
END SUBROUTINE SetMatrix

END PROGRAM main
