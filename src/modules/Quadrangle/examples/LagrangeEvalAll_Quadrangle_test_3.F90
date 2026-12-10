!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing LagrangeEvalAll_Quadrangle with interpolation points
! given as an expression or a constant, which needs INTENT(IN)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadrangleInterpolationUtility, ONLY: LagrangeEvalAll_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: LagrangeEvalAll_Quadrangle_
USE ReferenceQuadrangle_Method, ONLY: RefCoord_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: nodes(2, 4) = RESHAPE( &
                        [-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                         1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
!! vertices of the biunit square
REAL(DFP), PARAMETER :: x(2, 1) = RESHAPE([0.5_DFP, -0.5_DFP], [2, 1])
!! evaluation point
REAL(DFP), PARAMETER :: e(4) = [0.1875_DFP, 0.5625_DFP, 0.1875_DFP, &
                                0.0625_DFP]
!! bilinear shape functions (1 +/- x) * (1 +/- y) / 4 at the point
LOGICAL(LGT), PARAMETER :: firstCall = .TRUE.

! Test 1: function form, xij is an expression
BLOCK
  REAL(DFP) :: y1(4), y2(1, 4)

  y1 = LagrangeEvalAll_Quadrangle(order=1_I4B, x=x(:, 1), &
                                  xij=RefCoord_Quadrangle("BIUNIT"))
  CALL OK(MAXVAL(ABS(y1 - e)) .LT. tol, "one point: xij is an expression")

  y2 = LagrangeEvalAll_Quadrangle(order=1_I4B, x=x, &
                                  xij=RefCoord_Quadrangle("BIUNIT"))
  CALL OK(MAXVAL(ABS(y2(1, :) - e)) .LT. tol, &
          "many points: xij is an expression")
END BLOCK

! Test 2: subroutine form, xij and firstCall are constants
BLOCK
  REAL(DFP) :: y1(4), y2(1, 4), coeff(4, 4), xx(1, 4)
  INTEGER(I4B) :: tsize, nrow, ncol

  CALL LagrangeEvalAll_Quadrangle_(order=1_I4B, x=x(:, 1), xij=nodes, &
                                   ans=y1, tsize=tsize, coeff=coeff, &
                                   firstCall=firstCall)
  CALL OK(MAXVAL(ABS(y1 - e)) .LT. tol, "one point: xij is a constant")

  CALL LagrangeEvalAll_Quadrangle_(order=1_I4B, x=x, xij=nodes, ans=y2, &
                                   nrow=nrow, ncol=ncol, coeff=coeff, &
                                   firstCall=firstCall)
  CALL OK(MAXVAL(ABS(y2(1, :) - e)) .LT. tol, &
          "many points: xij is a constant")

  CALL LagrangeEvalAll_Quadrangle_(order=1_I4B, x=x, xij=nodes, ans=y2, &
                                   nrow=nrow, ncol=ncol, coeff=coeff, &
                                   xx=xx, firstCall=firstCall)
  CALL OK(MAXVAL(ABS(y2(1, :) - e)) .LT. tol, &
          "work arrays: xij is a constant")
END BLOCK

END PROGRAM main
