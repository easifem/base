!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: RecursiveNode3D weights asymmetric Jacobi points like 2D
!
! The recursive node of multi-index a = (a1, a2, a3, a4) is
!
!   x(a) = sum_i w(n - a_i) T(a \ i) / sum_i w(n - a_i),
!
! where T(a \ i) is the triangle node of a without entry i (with a zero
! put back at position i), and w(m) is the first barycentric coordinate
! of the 1D recursive node m (column m + 1 of RecursiveNode1D).
! The triangle construction uses the same weights. This test checks the
! interior node (2, 1, 1, 1) of order 5 for GaussJacobiLobatto points
! with alpha = 1 and beta = 0, which are not symmetric.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussJacobiLobatto
USE GlobalData, ONLY: I4B
USE IntegerUtility, ONLY: GetMultiIndices
USE RecursiveNodesUtility, ONLY: RecursiveNode1D
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE RecursiveNodesUtility, ONLY: RecursiveNode3D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.0_DFP
INTEGER(I4B), PARAMETER :: order = 5_I4B

! Test 1: interior tetrahedron node uses the 1D recursive weights
BLOCK
  REAL(DFP), ALLOCATABLE :: n1(:, :), t3(:, :), t4(:, :), n3(:, :)
  REAL(DFP) :: w(order + 1), p1(3), p4(3), expected(4), wsum
  INTEGER(I4B) :: j3, j4, jt

  n1 = RecursiveNode1D(order=order, ipType=GaussJacobiLobatto, &
                       alpha=alpha, beta=beta)
  w = n1(1, 1:order + 1)

  t3 = RecursiveNode2D(order=3_I4B, ipType=GaussJacobiLobatto, &
                       alpha=alpha, beta=beta)
  t4 = RecursiveNode2D(order=4_I4B, ipType=GaussJacobiLobatto, &
                       alpha=alpha, beta=beta)
  n3 = RecursiveNode3D(order=order, ipType=GaussJacobiLobatto, &
                       alpha=alpha, beta=beta)

  j3 = FindColumn(GetMultiIndices(n=3_I4B, d=2_I4B), [1, 1, 1])
  j4 = FindColumn(GetMultiIndices(n=4_I4B, d=2_I4B), [2, 1, 1])
  jt = FindColumn(GetMultiIndices(n=order, d=3_I4B), [2, 1, 1, 1])

  ! a \ 1 = (1, 1, 1), sum 3, weight w(order - 2)
  p1 = t3(:, j3)
  ! a \ i = (2, 1, 1) for i = 2, 3, 4, sum 4, weight w(order - 1)
  p4 = t4(:, j4)

  expected = w(4) * [0.0_DFP, p1(1), p1(2), p1(3)] &
             + w(5) * [p4(1), 0.0_DFP, p4(2), p4(3)] &
             + w(5) * [p4(1), p4(2), 0.0_DFP, p4(3)] &
             + w(5) * [p4(1), p4(2), p4(3), 0.0_DFP]
  wsum = w(4) + 3.0_DFP * w(5)
  expected = expected / wsum

  CALL OK(ALL(ABS(n3(:, jt) - expected) .LT. tol), &
          "node (2,1,1,1) uses the 1D recursive weights")
END BLOCK

CONTAINS

! Returns the column of indices that equals tuple, or 0.
FUNCTION FindColumn(indices, tuple) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: indices(:, :)
  !! multi-indices, one per column
  INTEGER(I4B), INTENT(IN) :: tuple(:)
  !! tuple to find
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: jj

  ans = 0
  DO jj = 1, SIZE(indices, 2)
    IF (ALL(indices(:, jj) .EQ. tuple)) THEN
      ans = jj
      RETURN
    END IF
  END DO
END FUNCTION FindColumn

END PROGRAM main
