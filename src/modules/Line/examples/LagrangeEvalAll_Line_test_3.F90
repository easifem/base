!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Lagrange values, gradients and Laplacians with
! firstCall = .FALSE. and no coeff.
!
! Without `coeff` the routines must compute the coefficients
! themselves, whatever `firstCall` says.
! Nodes are -1, 1, 0. The basis is l1 = (x**2 - x)/2,
! l2 = (x**2 + x)/2, l3 = 1 - x**2.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line
USE LineInterpolationUtility, ONLY: LagrangeGradientEvalAll_Line
USE LineInterpolationUtility, ONLY: LagrangeLaplacianEvalAll_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
LOGICAL(LGT), PARAMETER :: notFirst = .FALSE.
REAL(DFP) :: nodes(1, 3), x(1, 2)
REAL(DFP) :: yp(3), ym(3), dyp(3), dym(3), d2y(3)

nodes(1, :) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
x(1, :) = [0.5_DFP, -0.5_DFP]
! values at x = 0.5 and x = -0.5
yp = [-0.125_DFP, 0.375_DFP, 0.75_DFP]
ym = [0.375_DFP, -0.125_DFP, 0.75_DFP]
! first derivatives at x = 0.5 and x = -0.5
dyp = [0.0_DFP, 1.0_DFP, -1.0_DFP]
dym = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
! second derivatives (constant)
d2y = [1.0_DFP, 1.0_DFP, -2.0_DFP]

! Test 1: values at many points
BLOCK
  REAL(DFP) :: y(2, 3)
  y = LagrangeEvalAll_Line(order=2_I4B, x=x, xij=nodes, &
                           firstCall=notFirst)
  CALL OK(MAXVAL(ABS(y(1, :) - yp)) < tol .AND. &
          MAXVAL(ABS(y(2, :) - ym)) < tol, &
          "values: firstCall false, no coeff")
END BLOCK

! Test 2: gradients at many points
BLOCK
  REAL(DFP) :: dy(2, 3, 1)
  dy = LagrangeGradientEvalAll_Line(order=2_I4B, x=x, xij=nodes, &
                                    firstCall=notFirst)
  CALL OK(MAXVAL(ABS(dy(1, :, 1) - dyp)) < tol .AND. &
          MAXVAL(ABS(dy(2, :, 1) - dym)) < tol, &
          "gradients: firstCall false, no coeff")
END BLOCK

! Test 3: Laplacians at many points
BLOCK
  REAL(DFP) :: d2(2, 3)
  d2 = LagrangeLaplacianEvalAll_Line(order=2_I4B, x=x, xij=nodes, &
                                     firstCall=notFirst)
  CALL OK(MAXVAL(ABS(d2(1, :) - d2y)) < tol .AND. &
          MAXVAL(ABS(d2(2, :) - d2y)) < tol, &
          "Laplacians: firstCall false, no coeff")
END BLOCK

END PROGRAM main
