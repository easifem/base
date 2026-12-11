!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: L2 projection with an expression for func
!
! The inputs of the projection are INTENT(IN). So func can be an
! expression, and the shape data can be read-only. The quadrature points
! are the nodes, so the dofs are the values of the function.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd

elemsd%nips = 2
elemsd%nns = 2
elemsd%N = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
elemsd%ws = [1.0_DFP, 1.0_DFP]
elemsd%js = [1.0_DFP, 1.0_DFP]
elemsd%thickness = [1.0_DFP, 1.0_DFP]

CALL TestSpace(elemsd)
CALL TestSpaceTime(elemsd)

CONTAINS

! Test 1: function of space, func is an expression
SUBROUTINE TestSpace(sd)
  TYPE(ElemShapeData_), INTENT(IN) :: sd
  REAL(DFP) :: func(2), ans(2), massMat(2, 2)
  INTEGER(I4B) :: tsize, ipiv(2)

  func = [1.0_DFP, 2.0_DFP]
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=sd, func=2.0_DFP * func, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%no, tVertices=2_I4B)
  CALL OK(tsize .EQ. 2, "space: tsize")
  CALL OK(ALL(ABS(ans - [2.0_DFP, 4.0_DFP]) .LT. tol), "space: ans")
END SUBROUTINE TestSpace

! Test 2: function of space and time, func is an expression
SUBROUTINE TestSpaceTime(sd)
  TYPE(ElemShapeData_), INTENT(IN) :: sd
  REAL(DFP) :: func(2, 2), ans(4), massMat(4, 4)
  INTEGER(I4B) :: tsize, ipiv(4)

  func = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=sd, timeElemsd=sd, func=2.0_DFP * func, ans=ans, &
    tsize=tsize, massMat=massMat, ipiv=ipiv, skipVertices=math%no, &
    tSpaceVertices=2_I4B, tTimeVertices=2_I4B)
  CALL OK(tsize .EQ. 4, "space-time: tsize")
  CALL OK(ALL(ABS(ans - [2.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]) &
              .LT. tol), "space-time: ans")
END SUBROUTINE TestSpaceTime

END PROGRAM main
