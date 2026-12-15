!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing TensorQuadraturePoint_Triangle and its subroutine form

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: TensorQuadraturePoint_Triangle
USE TriangleInterpolationUtility, ONLY: TensorQuadraturePoint_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: rule for a given order, 4 x 3 points for order 3
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: ans(3, 12)
  INTEGER(I4B) :: nrow, ncol

  q = TensorQuadraturePoint_Triangle(order=3_I4B, &
                                     quadType=qpopt%GaussLegendre, &
                                     refTriangle="UNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [3, 12]), "order 3: shape")
  CALL OK(ABS(SUM(q(3, :)) - 0.5_DFP) .LT. tol, "order 3: area")
  CALL OK(ABS(SUM(q(1, :) * q(3, :)) - 1.0_DFP / 6.0_DFP) .LT. tol, &
          "order 3: integral of x")

  CALL TensorQuadraturePoint_Triangle_(order=3_I4B, &
                                       quadType=qpopt%GaussLegendre, &
                                       refTriangle="UNIT", ans=ans, &
                                       nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 12, "order 3 subroutine: size")
  CALL OK(MAXVAL(ABS(q - ans)) .LT. tol, "order 3 subroutine: same rule")
END BLOCK

! Test 2: rule for given point counts
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: ans(3, 12)
  INTEGER(I4B) :: nrow, ncol

  q = TensorQuadraturePoint_Triangle(nipsx=[4_I4B], nipsy=[3_I4B], &
                                     quadType=qpopt%GaussLegendre, &
                                     refTriangle="UNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [3, 12]), "4 x 3 points: shape")
  CALL OK(ABS(SUM(q(3, :)) - 0.5_DFP) .LT. tol, "4 x 3 points: area")

  CALL TensorQuadraturePoint_Triangle_(nipsx=[4_I4B], nipsy=[3_I4B], &
                                       quadType=qpopt%GaussLegendre, &
                                       refTriangle="UNIT", ans=ans, &
                                       nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 12, "4 x 3 subroutine: size")
  CALL OK(MAXVAL(ABS(q - ans)) .LT. tol, "4 x 3 subroutine: same rule")
END BLOCK

END PROGRAM main
