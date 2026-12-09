!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Gradient sizes are zero for an unsupported element.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE HierarchicalPolynomialUtility, ONLY: HierarchicalGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: x(3, 1)
REAL(DFP) :: y(1, 4, 3)
INTEGER(I4B) :: forder(3, 4), forient(3, 4)
INTEGER(I4B) :: dim1, dim2, dim3

x = 0.0_DFP
forder = 1
forient = 1
dim1 = -7
dim2 = -7
dim3 = -7

! Tetrahedron is not supported: the routine prints an error
CALL HierarchicalGradientEvalAll_(elemType=Tetrahedron, xij=x, ans=y, &
  dim1=dim1, dim2=dim2, dim3=dim3, domainName="UNIT", &
  cellOrder=[1_I4B], faceOrder=forder, edgeOrder=[1_I4B], &
  cellOrient=[1_I4B], faceOrient=forient, edgeOrient=[1_I4B])

CALL OK(ALL([dim1, dim2, dim3] == 0), &
        "HierarchicalGradientEvalAll_: zero sizes for Tetrahedron")
END PROGRAM main
