!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetSymEigenJacobi for matrices with small entries

PROGRAM main
USE EigenUtility, ONLY: GetSymEigenJacobi
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: entries below 1.0E-10, the eigenvalues are 3 * c and c
BLOCK
  REAL(DFP), PARAMETER :: c = 1.0E-11_DFP
  REAL(DFP) :: mat(2, 2), w(2), v(2, 2)
  mat = c * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=50_I4B)
  CALL OK(ALL(ABS(w / c - [3.0_DFP, 1.0_DFP]) .LE. tol), &
          "2 by 2, eigenvalues")
  CALL OK(IsEigen(mat / c, w / c, v), "2 by 2, eigenvectors")
END BLOCK

! Test 2: the same 3 by 3 matrix at different scales
BLOCK
  REAL(DFP), PARAMETER :: scales(5) = [1.0E-20_DFP, 1.0E-10_DFP, &
                                       1.0E-8_DFP, 1.0_DFP, 1.0E+10_DFP]
  REAL(DFP) :: mat(3, 3), w(3), v(3, 3), c, trace
  INTEGER(I4B) :: ii
  LOGICAL :: isok(5), isTrace(5)
  DO ii = 1, 5
    c = scales(ii)
    mat = c * RESHAPE([4.0_DFP, 1.0_DFP, -2.0_DFP, &
                       1.0_DFP, 3.0_DFP, 0.5_DFP, &
                       -2.0_DFP, 0.5_DFP, 1.0_DFP], [3, 3])
    CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                           maxIter=50_I4B)
    trace = SUM(w) / c
    isTrace(ii) = ABS(trace - 8.0_DFP) .LE. tol
    isok(ii) = IsEigen(mat / c, w / c, v)
  END DO
  CALL OK(ALL(isTrace), "3 by 3, sum of the eigenvalues")
  CALL OK(ALL(isok), "3 by 3, eigenvectors")
END BLOCK

! Test 3: the zero matrix
BLOCK
  REAL(DFP) :: mat(3, 3), w(3), v(3, 3)
  mat = 0.0_DFP
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=50_I4B)
  CALL OK(ALL(ABS(w) .LE. 0.0_DFP), "zero matrix, eigenvalues")
  CALL OK(IsEigen(mat, w, v), "zero matrix, eigenvectors")
END BLOCK

! Test 4: the lower triangle is not read
BLOCK
  REAL(DFP) :: mat(2, 2), w(2), v(2, 2)
  mat = RESHAPE([2.0_DFP, 1.0E+30_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
  CALL GetSymEigenJacobi(mat=mat, eigenValues=w, eigenVectors=v, &
                         maxIter=50_I4B)
  CALL OK(ALL(ABS(w - [3.0_DFP, 1.0_DFP]) .LE. tol), &
          "lower triangle is not read")
END BLOCK

CONTAINS

! True if mat * v = v * diag(w), TRANSPOSE(v) * v = I and w is decreasing
PURE FUNCTION IsEigen(mat, w, v) RESULT(ans)
  REAL(DFP), INTENT(IN) :: mat(:, :), w(:), v(:, :)
  LOGICAL :: ans
  REAL(DFP) :: r(SIZE(w), SIZE(w)), q(SIZE(w), SIZE(w))
  INTEGER(I4B) :: ii, n
  n = SIZE(w)
  r = MATMUL(mat, v)
  q = MATMUL(TRANSPOSE(v), v)
  DO ii = 1, n
    r(:, ii) = r(:, ii) - w(ii) * v(:, ii)
    q(ii, ii) = q(ii, ii) - 1.0_DFP
  END DO
  ans = ALL(ABS(r) .LE. tol) .AND. ALL(ABS(q) .LE. tol) &
        .AND. ALL(w(1:n - 1) .GE. w(2:n))
END FUNCTION IsEigen

END PROGRAM main
