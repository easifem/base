!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing LagrangeGradientEvalAll_Quadrangle with interpolation
! points given as an expression or a constant, which needs INTENT(IN)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadrangleInterpolationUtility, &
  ONLY: LagrangeGradientEvalAll_Quadrangle
USE QuadrangleInterpolationUtility, &
  ONLY: LagrangeGradientEvalAll_Quadrangle_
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
REAL(DFP), PARAMETER :: dx(4) = [-0.375_DFP, 0.375_DFP, 0.125_DFP, &
                                 -0.125_DFP]
!! x derivatives of the bilinear shape functions at the point
REAL(DFP), PARAMETER :: dy(4) = [-0.125_DFP, -0.375_DFP, 0.375_DFP, &
                                 0.125_DFP]
!! y derivatives of the bilinear shape functions at the point
LOGICAL(LGT), PARAMETER :: firstCall = .TRUE.

! Test 1: function form, xij is an expression
BLOCK
  REAL(DFP) :: g(1, 4, 2)

  g = LagrangeGradientEvalAll_Quadrangle(order=1_I4B, x=x, &
                                         xij=RefCoord_Quadrangle("BIUNIT"))
  CALL OK(MAXVAL(ABS(g(1, :, 1) - dx)) .LT. tol, "xij is an expression: dx")
  CALL OK(MAXVAL(ABS(g(1, :, 2) - dy)) .LT. tol, "xij is an expression: dy")
END BLOCK

! Test 2: subroutine form, xij and firstCall are constants
BLOCK
  REAL(DFP) :: g(1, 4, 2), coeff(4, 4)
  INTEGER(I4B) :: dim1, dim2, dim3

  CALL LagrangeGradientEvalAll_Quadrangle_(order=1_I4B, x=x, xij=nodes, &
                                           ans=g, dim1=dim1, dim2=dim2, &
                                           dim3=dim3, coeff=coeff, &
                                           firstCall=firstCall)
  CALL OK(MAXVAL(ABS(g(1, :, 1) - dx)) .LT. tol, "xij is a constant: dx")
  CALL OK(MAXVAL(ABS(g(1, :, 2) - dy)) .LT. tol, "xij is a constant: dy")
END BLOCK

END PROGRAM main
