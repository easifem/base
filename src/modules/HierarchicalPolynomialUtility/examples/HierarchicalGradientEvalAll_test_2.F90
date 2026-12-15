!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: HierarchicalGradientEvalAll returns zeros for an unsupported
! element.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE HierarchicalPolynomialUtility, ONLY: HierarchicalGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: x(3, 2)
REAL(DFP), ALLOCATABLE :: y(:, :, :)
INTEGER(I4B) :: forder(3, 4), forient(3, 4), eorder(6)

x = 0.25_DFP
forder = 1
forient = 1
eorder = 1

! Tetrahedron is not supported: the routine prints an error
y = HierarchicalGradientEvalAll(elemType=Tetrahedron, xij=x, &
  domainName="UNIT", cellOrder=[1_I4B], faceOrder=forder, &
  edgeOrder=eorder, cellOrient=[1_I4B], faceOrient=forient, &
  edgeOrient=eorder)

CALL OK(ALL(SHAPE(y) == [2, 4, 3]), &
        "HierarchicalGradientEvalAll: Tetrahedron shape")
CALL OK(ALL(y == 0.0_DFP), &
        "HierarchicalGradientEvalAll: Tetrahedron zero values")
END PROGRAM main
