!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: L2 projection of the constant 1 in space and time
!
! The space and time elements are the line [-1, 1] with 3 Gauss points. The
! shape functions are (1-x)/2, (1+x)/2 and the bubble 1-x**2. Entry
! ans((a - 1) * nns + I) belongs to space function I and time function a.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(3)

x = [-SQRT(0.6_DFP), 0.0_DFP, SQRT(0.6_DFP)]

! Test 1: linear in space and time, all dofs are 1
BLOCK
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: ans(5), massMat(5, 5)
  INTEGER(I4B) :: tsize, ipiv(5)

  CALL SetLine(elemsd, nns=2_I4B)
  CALL SetLine(timeElemsd, nns=2_I4B)
  ans = 99.0_DFP
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, timeElemsd=timeElemsd, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%no, &
    tSpaceVertices=2_I4B, tTimeVertices=2_I4B)
  CALL OK(tsize .EQ. 4, "linear: tsize")
  CALL OK(ALL(ABS(ans(1:4) - 1.0_DFP) .LT. tol), "linear: ans")
  CALL OK(ABS(ans(5) - 99.0_DFP) .LT. tol, &
          "linear: rest of ans is not changed")
END BLOCK

! Test 2: quadratic in space, the space bubble dofs are 0
BLOCK
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: ans(6), massMat(6, 6)
  INTEGER(I4B) :: tsize, ipiv(6)

  CALL SetLine(elemsd, nns=3_I4B)
  CALL SetLine(timeElemsd, nns=2_I4B)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, timeElemsd=timeElemsd, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%no, &
    tSpaceVertices=2_I4B, tTimeVertices=2_I4B)
  CALL OK(tsize .EQ. 6, "quadratic: tsize")
  CALL OK(ALL(ABS(ans - [1.0_DFP, 1.0_DFP, 0.0_DFP, &
                         1.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "quadratic: ans")
END BLOCK

! Test 3: skip the space vertices only
BLOCK
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: ans(6), massMat(6, 6)
  INTEGER(I4B) :: tsize, ipiv(6)

  CALL SetLine(elemsd, nns=3_I4B)
  CALL SetLine(timeElemsd, nns=2_I4B)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, timeElemsd=timeElemsd, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tSpaceVertices=2_I4B, tTimeVertices=0_I4B)
  CALL OK(tsize .EQ. 2, "skip space: tsize")
  CALL OK(ALL(ABS(ans(1:2) - 1.25_DFP) .LT. tol), "skip space: ans")
END BLOCK

! Test 4: skip the space and time vertices
BLOCK
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: ans(9), massMat(9, 9)
  INTEGER(I4B) :: tsize, ipiv(9)

  CALL SetLine(elemsd, nns=3_I4B)
  CALL SetLine(timeElemsd, nns=3_I4B)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, timeElemsd=timeElemsd, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tSpaceVertices=2_I4B, tTimeVertices=2_I4B)
  CALL OK(tsize .EQ. 1, "skip space and time: tsize")
  CALL OK(ABS(ans(1) - 1.5625_DFP) .LT. tol, "skip space and time: ans")
END BLOCK

! Test 5: skipVertices without a bubble in time gives no dof
BLOCK
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: ans(6), massMat(6, 6)
  INTEGER(I4B) :: tsize, ipiv(6)

  CALL SetLine(elemsd, nns=3_I4B)
  CALL SetLine(timeElemsd, nns=2_I4B)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, timeElemsd=timeElemsd, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tSpaceVertices=2_I4B, tTimeVertices=2_I4B)
  CALL OK(tsize .EQ. 0, "no bubble in time: tsize is 0")
END BLOCK

CONTAINS

! Sets the shape data of the line with nns = 2 or 3 shape functions
SUBROUTINE SetLine(elemsd, nns)
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
  INTEGER(I4B), INTENT(IN) :: nns
  REAL(DFP) :: N(3, 3)

  N(1, :) = 0.5_DFP * (1.0_DFP - x)
  N(2, :) = 0.5_DFP * (1.0_DFP + x)
  N(3, :) = 1.0_DFP - x**2

  elemsd%nips = 3
  elemsd%nns = nns
  elemsd%N = N(1:nns, :)
  elemsd%ws = [5.0_DFP, 8.0_DFP, 5.0_DFP] / 9.0_DFP
  elemsd%js = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  elemsd%thickness = [1.0_DFP, 1.0_DFP, 1.0_DFP]
END SUBROUTINE SetLine

END PROGRAM main
