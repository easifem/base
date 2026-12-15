!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing LagrangeEvalAll_Prism
!
! Lagrange polynomial i is 1 at node i and 0 at the other nodes.
! The polynomials sum to 1 at every point.

PROGRAM main
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism_
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: x0(3) = [0.2_DFP, 0.3_DFP, 0.7_DFP]
!! a point inside the unit prism
INTEGER(I4B) :: ii, jj
INTEGER(I4B) :: basisTypes(3)

basisTypes = [polyopt%Monomial, polyopt%Orthogonal, polyopt%Hierarchical]

! Test 1: Kronecker delta at the nodes, unit prism, orders 1 to 4
DO ii = 1, 4
  DO jj = 1, 3
    CALL CheckDelta(order=ii, refPrism="UNIT", basisType=basisTypes(jj))
  END DO
END DO

! Test 2: Kronecker delta at the nodes, biunit prism
DO jj = 1, 3
  CALL CheckDelta(order=3_I4B, refPrism="BIUNIT", basisType=basisTypes(jj))
END DO

! Test 3: one point, partition of unity, same value for each basis
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: ans(40), ans2(40)
  xij = EquidistancePoint_Prism(order=3_I4B)
  ans = LagrangeEvalAll_Prism(order=3_I4B, x=x0, xij=xij)
  CALL OK(ABS(SUM(ans) - 1.0_DFP) .LT. tol, "one point: sum is 1")
  ans2 = LagrangeEvalAll_Prism(order=3_I4B, x=x0, xij=xij, &
                               basisType=polyopt%Orthogonal)
  CALL OK(ALL(ABS(ans - ans2) .LT. tol), &
          "one point: orthogonal basis gives the same values")
END BLOCK

! Test 4: subroutine forms and reuse of the coefficients
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: coeff(18, 18), ans1(18), ans2(2, 18), x(3, 2), ref(2, 18)
  INTEGER(I4B) :: tsize, nrow, ncol
  xij = EquidistancePoint_Prism(order=2_I4B)
  x(:, 1) = x0
  x(:, 2) = [0.1_DFP, 0.1_DFP, 0.1_DFP]
  ref = LagrangeEvalAll_Prism(order=2_I4B, x=x, xij=xij)

  CALL LagrangeEvalAll_Prism_(order=2_I4B, x=x0, xij=xij, ans=ans1, &
                              tsize=tsize, coeff=coeff, firstCall=.TRUE.)
  CALL OK(tsize .EQ. 18, "subroutine, one point: tsize is 18")
  CALL OK(ALL(ABS(ans1 - ref(1, :)) .LT. tol), &
          "subroutine, one point: values")

  CALL LagrangeEvalAll_Prism_(order=2_I4B, x=x, xij=xij, ans=ans2, &
                              nrow=nrow, ncol=ncol, coeff=coeff, &
                              firstCall=.FALSE.)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 18, &
          "subroutine, several points: nrow and ncol")
  CALL OK(ALL(ABS(ans2 - ref) .LT. tol), &
          "subroutine, several points: values with stored coefficients")
END BLOCK

CONTAINS

! Checks the Kronecker delta property at the equidistant nodes
SUBROUTINE CheckDelta(order, refPrism, basisType)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the Lagrange polynomials
  CHARACTER(*), INTENT(IN) :: refPrism
  !! reference prism of the nodes
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis used to build the polynomials

  REAL(DFP), ALLOCATABLE :: xij(:, :), ans(:, :), eye(:, :)
  INTEGER(I4B) :: n, kk
  CHARACTER(64) :: label

  xij = EquidistancePoint_Prism(order=order, xij=RefCoord_Prism(refPrism))
  n = SIZE(xij, 2)
  ALLOCATE (eye(n, n))
  eye = 0.0_DFP
  DO kk = 1, n
    eye(kk, kk) = 1.0_DFP
  END DO

  ans = LagrangeEvalAll_Prism(order=order, x=xij, xij=xij, &
                              refPrism=refPrism, basisType=basisType)
  WRITE (label, "(A, A, I0, A, I0)") TRIM(refPrism), ", order ", order, &
    ", basis ", basisType
  CALL OK(ALL(ABS(ans - eye) .LT. tol), TRIM(label)//": delta at nodes")
END SUBROUTINE CheckDelta

END PROGRAM main
