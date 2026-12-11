!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Jacobian determinant js of a point facet

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE ElemShapeData_Method, ONLY: Initiate
USE ElemShapeData_Method, ONLY: SetJs
USE ElemShapeData_Method, ONLY: SetNormal
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: facet

! Test 1: point facet of a 1D cell, js = 1 and the normal is zero
BLOCK
  CALL Initiate(obj=facet, nsd=1, xidim=0, nns=1, nips=1)
  facet%js = 5.0_DFP
  facet%normal = 5.0_DFP
  CALL SetJs(obj=facet)
  CALL SetNormal(obj=facet)
  CALL OK(ABS(facet%js(1) - 1.0_DFP) .LT. tol, "point in 1D: js = 1")
  CALL OK(ALL(ABS(facet%normal) .LT. tol), "point in 1D: normal = 0")
END BLOCK

! Test 2: array form, point in 2D
BLOCK
  REAL(DFP) :: jacobian(2, 0, 2), js(3)

  js = 5.0_DFP
  CALL SetJs(jacobian=jacobian, js=js, nsd=2, xidim=0, nips=2)
  CALL OK(ALL(ABS(js(1:2) - 1.0_DFP) .LT. tol), "point in 2D: js = 1")
  CALL OK(ABS(js(3) - 5.0_DFP) .LT. tol, "js after nips is unchanged")
END BLOCK

END PROGRAM main
