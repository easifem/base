!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing the accuracy of SymEigenValues3by3 for close eigenvalues

PROGRAM main
USE EigenUtility, ONLY: SymEigenValues3by3
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the two smallest eigenvalues are equal
CALL OK(MaxError([1.0_DFP, 1.0_DFP, 2.0_DFP]) .LT. tol, &
        "smallest equal")

! Test 2: the two largest eigenvalues are equal
CALL OK(MaxError([1.0_DFP, 2.0_DFP, 2.0_DFP]) .LT. tol, &
        "largest equal")

! Test 3: the two smallest eigenvalues are close
CALL OK(MaxError([1.0_DFP, 1.0_DFP + 1.0E-9_DFP, 2.0_DFP]) .LT. tol, &
        "smallest close")

! Test 4: the two largest eigenvalues are close
CALL OK(MaxError([1.0_DFP, 2.0_DFP - 1.0E-9_DFP, 2.0_DFP]) .LT. tol, &
        "largest close")

! Test 5: distinct eigenvalues, the middle one is the mean
CALL OK(MaxError([-1.0_DFP, 0.5_DFP, 2.0_DFP]) .LT. tol, "distinct")

CONTAINS

! Largest error of the eigenvalues of Q * diag(lambda) * Q^T, for 1000
! rotations Q
FUNCTION MaxError(lambda) RESULT(ans)
  REAL(DFP), INTENT(IN) :: lambda(3)
  !! eigenvalues in increasing order
  REAL(DFP) :: ans
  !! largest absolute error
  REAL(DFP) :: rot(3, 3), mat(3, 3), w(3), a, b
  INTEGER(I4B) :: ii, jj

  ans = 0.0_DFP
  DO ii = 1, 1000
    a = 0.37_DFP * ii
    b = 0.11_DFP * ii
    ! The columns of rot are orthonormal
    rot(:, 1) = [COS(a) * COS(b), SIN(a) * COS(b), -SIN(b)]
    rot(:, 2) = [-SIN(a), COS(a), 0.0_DFP]
    rot(:, 3) = [COS(a) * SIN(b), SIN(a) * SIN(b), COS(b)]

    mat = rot
    DO jj = 1, 3
      mat(:, jj) = lambda(jj) * mat(:, jj)
    END DO
    mat = MATMUL(mat, TRANSPOSE(rot))

    w = SymEigenValues3by3(mat)
    ans = MAX(ans, MAXVAL(ABS(w - lambda)))
  END DO
END FUNCTION MaxError

END PROGRAM main
