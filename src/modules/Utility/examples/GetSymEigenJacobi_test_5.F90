!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing the sorting and info of GetSymEigenJacobi

PROGRAM main
USE EigenUtility, ONLY: GetSymEigenJacobi
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: convergence in the last sweep
BLOCK
  REAL(DFP) :: mat(2, 2), w(2), v(2, 2)
  INTEGER(I4B) :: info
  mat = RESHAPE([1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP], [2, 2])
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=1, info=info)
  CALL OK(ALL(ABS(w - [3.0_DFP, -1.0_DFP]) .LT. tol), &
          "one sweep: decreasing order")
  CALL OK(ALL(ABS(MATMUL(mat, v(:, 1)) - 3.0_DFP * v(:, 1)) .LT. tol), &
          "one sweep: first eigenvector")
  CALL OK(info .EQ. 0, "one sweep: info")
END BLOCK

! Test 2: no convergence
BLOCK
  REAL(DFP) :: mat(3, 3), w(3), v(3, 3)
  INTEGER(I4B) :: info
  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, &
                 2.0_DFP, 5.0_DFP, 4.0_DFP, &
                 3.0_DFP, 4.0_DFP, 9.0_DFP], [3, 3])
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=1, info=info)
  CALL OK(info .NE. 0, "not converged: info")
  CALL OK(w(1) .GE. w(2) .AND. w(2) .GE. w(3), &
          "not converged: decreasing order")

  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=50, info=info)
  CALL OK(info .EQ. 0, "converged: info")
  CALL OK(w(1) .GE. w(2) .AND. w(2) .GE. w(3), &
          "converged: decreasing order")
END BLOCK

! Test 3: a diagonal matrix without any sweep, and without info
BLOCK
  REAL(DFP) :: mat(2, 2), w(2), v(2, 2)
  mat = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 2.0_DFP], [2, 2])
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, maxIter=1)
  CALL OK(ALL(ABS(w - [2.0_DFP, 1.0_DFP]) .LT. tol), "diagonal matrix")
END BLOCK

END PROGRAM main
