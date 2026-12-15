!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Hierarchical quadrangle gradients on the UNIT domain.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE HierarchicalPolynomialUtility, ONLY: HierarchicalGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: x(2, 1)
REAL(DFP) :: y(1, 4, 2)
INTEGER(I4B) :: forder(3, 4), forient(3, 4)
INTEGER(I4B) :: nr, nc, nd

! On the UNIT square, vertex 1 is N1 = (1 - x)(1 - y).
! At (0, 0) its gradient is (-1, -1).
x(:, 1) = [0.0_DFP, 0.0_DFP]
forder = 1
forient = 1

CALL HierarchicalGradientEvalAll_(elemType=Quadrangle, xij=x, ans=y, &
  dim1=nr, dim2=nc, dim3=nd, domainName="UNIT", &
  cellOrder=[1_I4B, 1_I4B], faceOrder=forder, edgeOrder=[1_I4B], &
  cellOrient=[1_I4B, 1_I4B, 1_I4B], faceOrient=forient, &
  edgeOrient=[1_I4B])

CALL OK(nr == 1 .AND. nc == 4 .AND. nd == 2, &
        "HierarchicalGradientEvalAll_: UNIT quad sizes")
CALL OK(ABS(y(1, 1, 1) + 1.0_DFP) < 1.0E-11_DFP, &
        "HierarchicalGradientEvalAll_: UNIT quad, dN1/dx at (0, 0)")
CALL OK(ABS(y(1, 1, 2) + 1.0_DFP) < 1.0E-11_DFP, &
        "HierarchicalGradientEvalAll_: UNIT quad, dN1/dy at (0, 0)")
END PROGRAM main
