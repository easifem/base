!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing the order of SymEigenValues3by3 for equal eigenvalues

PROGRAM main
USE EigenUtility, ONLY: SymEigenValues3by3
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the two smallest eigenvalues are equal
BLOCK
  REAL(DFP) :: mat(3, 3), w(3)
  mat = 0.0_DFP
  mat(1, 1) = -1.0_DFP
  mat(2, 2) = -1.0_DFP
  mat(3, 3) = 2.0_DFP
  w = SymEigenValues3by3(mat)
  CALL OK(ALL(w(1:2) .LE. w(2:3)), "smallest equal: increasing order")
  CALL OK(ALL(ABS(w - [-1.0_DFP, -1.0_DFP, 2.0_DFP]) .LT. tol), &
          "smallest equal: values")
END BLOCK

! Test 2: the two largest eigenvalues are equal
BLOCK
  REAL(DFP) :: mat(3, 3), w(3)
  mat = 0.0_DFP
  mat(1, 1) = 1.0_DFP
  mat(2, 2) = -2.0_DFP
  mat(3, 3) = 1.0_DFP
  w = SymEigenValues3by3(mat)
  CALL OK(ALL(w(1:2) .LE. w(2:3)), "largest equal: increasing order")
  CALL OK(ALL(ABS(w - [-2.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "largest equal: values")
END BLOCK

! Test 3: many diagonal matrices with two equal entries
BLOCK
  REAL(DFP) :: mat(3, 3), w(3)
  INTEGER(I4B) :: ii, nwrong
  nwrong = 0
  DO ii = 1, 100
    mat = 0.0_DFP
    mat(1, 1) = 0.1_DFP * ii
    mat(2, 2) = 0.1_DFP * ii
    mat(3, 3) = 0.7_DFP
    w = SymEigenValues3by3(mat)
    nwrong = nwrong + COUNT(w(1:2) .GT. w(2:3))
  END DO
  CALL OK(nwrong .EQ. 0, "100 matrices: increasing order")
END BLOCK

END PROGRAM main
