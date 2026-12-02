!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: L2 projection of a function of space
!
! The element is the line [-1, 1] with 3 Gauss points. The shape functions
! are (1-x)/2, (1+x)/2 and the bubble 1-x**2. A function in their span is
! projected exactly.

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

! Test 1: linear function, two shape functions
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: func(3), ans(2), massMat(2, 2)
  INTEGER(I4B) :: tsize, ipiv(2)

  CALL SetLine(elemsd, nns=2_I4B)
  func = 2.0_DFP + 3.0_DFP * x
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=func, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=math%no, tVertices=2_I4B)
  CALL OK(tsize .EQ. 2, "linear: tsize")
  CALL OK(ALL(ABS(ans - [-1.0_DFP, 5.0_DFP]) .LT. tol), "linear: ans")
END BLOCK

! Test 2: quadratic function, the arrays are larger than needed
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: func(4), ans(5), massMat(4, 5)
  INTEGER(I4B) :: tsize, ipiv(5)

  CALL SetLine(elemsd, nns=3_I4B)
  func(1:3) = 2.0_DFP + 3.0_DFP * x + 4.0_DFP * (1.0_DFP - x**2)
  func(4) = 1000.0_DFP
  ans = 99.0_DFP
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=func, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=math%no, tVertices=2_I4B)
  CALL OK(tsize .EQ. 3, "quadratic: tsize")
  CALL OK(ALL(ABS(ans(1:3) - [-1.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
          "quadratic: ans")
  CALL OK(ALL(ABS(ans(4:5) - 99.0_DFP) .LT. tol), &
          "quadratic: rest of ans is not changed")
END BLOCK

! Test 3: the result does not depend on js and thickness here
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: func(3), ans(3), massMat(3, 3)
  INTEGER(I4B) :: tsize, ipiv(3)

  CALL SetLine(elemsd, nns=3_I4B)
  elemsd%js = 0.25_DFP
  elemsd%thickness = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  func = 2.0_DFP + 3.0_DFP * x + 4.0_DFP * (1.0_DFP - x**2)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=func, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=math%no, tVertices=2_I4B)
  CALL OK(ALL(ABS(ans - [-1.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
          "js and thickness: ans")
END BLOCK

! Test 4: skipVertices, only the bubble is used
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: func(3), ans(3), massMat(3, 3)
  INTEGER(I4B) :: tsize, ipiv(3)

  CALL SetLine(elemsd, nns=3_I4B)
  func = 4.0_DFP * (1.0_DFP - x**2)
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=func, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=math%yes, tVertices=2_I4B)
  CALL OK(tsize .EQ. 1, "skipVertices: tsize")
  CALL OK(ABS(ans(1) - 4.0_DFP) .LT. tol, "skipVertices: ans")
END BLOCK

! Test 5: skipVertices without any bubble gives no dof
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: func(3), ans(2), massMat(2, 2)
  INTEGER(I4B) :: tsize, ipiv(2)

  CALL SetLine(elemsd, nns=2_I4B)
  func = 1.0_DFP
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=func, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=math%yes, tVertices=2_I4B)
  CALL OK(tsize .EQ. 0, "no bubble: tsize is 0")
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
