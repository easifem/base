!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing the eigenvalues of a 6 by 6 matrix in every build
!
! A build without USE_LAPACK95 uses the Jacobi method for this size.

PROGRAM main
USE EigenUtility, ONLY: GetSymEigenValues
USE EigenUtility, ONLY: GetSymEigenValues_
USE EigenUtility, ONLY: SymEigenValues
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = ACOS(-1.0_DFP)
REAL(DFP) :: mat(n, n), exact(n), w(n)
INTEGER(I4B) :: ii

! Tridiagonal matrix with 0 on the diagonal and -1 next to it. Its
! eigenvalues are -2 * COS(i * pi / (n + 1)).
mat = 0.0_DFP
DO ii = 1, n - 1
  mat(ii, ii + 1) = -1.0_DFP
  mat(ii + 1, ii) = -1.0_DFP
END DO
DO ii = 1, n
  exact(ii) = -2.0_DFP * COS(ii * pi / (n + 1))
END DO

! Test 1: SymEigenValues
w = SymEigenValues(mat)
CALL OK(ALL(ABS(w - exact) .LT. tol), "SymEigenValues")

! Test 2: GetSymEigenValues
w = 0.0_DFP
CALL GetSymEigenValues(mat=mat, eigenValues=w)
CALL OK(ALL(ABS(w - exact) .LT. tol), "GetSymEigenValues")

! Test 3: GetSymEigenValues_, which may overwrite mat
w = 0.0_DFP
CALL GetSymEigenValues_(mat=mat, eigenValues=w)
CALL OK(ALL(ABS(w - exact) .LT. tol), "GetSymEigenValues_")

END PROGRAM main
