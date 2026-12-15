!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing LagrangeGradientEvalAll_Prism
!
! The gradients are compared with central differences of
! LagrangeEvalAll_Prism. The gradients of all polynomials sum to zero.

PROGRAM main
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism
USE PrismInterpolationUtility, ONLY: LagrangeGradientEvalAll_Prism
USE PrismInterpolationUtility, ONLY: LagrangeGradientEvalAll_Prism_
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
REAL(DFP), PARAMETER :: h = 1.0E-6_DFP
INTEGER(I4B) :: jj
INTEGER(I4B) :: basisTypes(3)

basisTypes = [polyopt%Monomial, polyopt%Orthogonal, polyopt%Hierarchical]

! Test 1: unit prism, order 3, each basis
DO jj = 1, 3
  CALL CheckGradient(order=3_I4B, refPrism="UNIT", basisType=basisTypes(jj))
END DO

! Test 2: biunit prism, order 2, each basis
DO jj = 1, 3
  CALL CheckGradient(order=2_I4B, refPrism="BIUNIT", &
                     basisType=basisTypes(jj))
END DO

! Test 3: subroutine form
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(3, 2), ans(2, 18, 3), ref(2, 18, 3)
  INTEGER(I4B) :: dim1, dim2, dim3
  xij = EquidistancePoint_Prism(order=2_I4B)
  x(:, 1) = [0.2_DFP, 0.3_DFP, 0.7_DFP]
  x(:, 2) = [0.1_DFP, 0.6_DFP, 0.2_DFP]
  ref = LagrangeGradientEvalAll_Prism(order=2_I4B, x=x, xij=xij)
  CALL LagrangeGradientEvalAll_Prism_(order=2_I4B, x=x, xij=xij, ans=ans, &
                                      dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. [2, 18, 3]), &
          "subroutine: dim1, dim2 and dim3")
  CALL OK(ALL(ABS(ans - ref) .LT. tol), "subroutine: same gradients")
END BLOCK

CONTAINS

! Compares the gradients with central differences at two points
SUBROUTINE CheckGradient(order, refPrism, basisType)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the Lagrange polynomials
  CHARACTER(*), INTENT(IN) :: refPrism
  !! reference prism of the nodes
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis used to build the polynomials

  REAL(DFP), ALLOCATABLE :: xij(:, :), grad(:, :, :), fp(:, :), fm(:, :)
  REAL(DFP) :: x(3, 2), xp(3, 2), xm(3, 2), maxErr
  INTEGER(I4B) :: dd
  CHARACTER(64) :: label

  xij = EquidistancePoint_Prism(order=order, xij=RefCoord_Prism(refPrism))
  x(:, 1) = [0.2_DFP, 0.3_DFP, 0.7_DFP]
  x(:, 2) = [0.1_DFP, 0.6_DFP, 0.2_DFP]
  IF (refPrism(1:1) .EQ. "B") x = 2.0_DFP * x - 1.0_DFP

  grad = LagrangeGradientEvalAll_Prism(order=order, x=x, xij=xij, &
                                       refPrism=refPrism, &
                                       basisType=basisType)
  maxErr = 0.0_DFP
  DO dd = 1, 3
    xp = x
    xm = x
    xp(dd, :) = xp(dd, :) + h
    xm(dd, :) = xm(dd, :) - h
    fp = LagrangeEvalAll_Prism(order=order, x=xp, xij=xij, &
                               refPrism=refPrism, basisType=basisType)
    fm = LagrangeEvalAll_Prism(order=order, x=xm, xij=xij, &
                               refPrism=refPrism, basisType=basisType)
    maxErr = MAX(maxErr, MAXVAL(ABS(grad(:, :, dd) &
                                    - (fp - fm) / (2.0_DFP * h))))
  END DO

  WRITE (label, "(A, A, I0, A, I0)") TRIM(refPrism), ", order ", order, &
    ", basis ", basisType
  CALL OK(maxErr .LT. tol, TRIM(label)//": matches central differences")
  CALL OK(ALL(ABS(SUM(grad, dim=2)) .LT. tol), &
          TRIM(label)//": gradients sum to zero")
END SUBROUTINE CheckGradient

END PROGRAM main
