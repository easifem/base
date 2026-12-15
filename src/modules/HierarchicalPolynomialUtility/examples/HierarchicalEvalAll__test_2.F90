!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Hierarchical quadrangle basis on the UNIT domain.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE HierarchicalPolynomialUtility, ONLY: HierarchicalEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: x(2, 2)
REAL(DFP) :: y(2, 4)
INTEGER(I4B) :: forder(3, 4), forient(3, 4)
INTEGER(I4B) :: nr, nc

! vertices (0, 0) and (1, 1) of the UNIT quadrangle
x(:, 1) = [0.0_DFP, 0.0_DFP]
x(:, 2) = [1.0_DFP, 1.0_DFP]
forder = 1
forient = 1

CALL HierarchicalEvalAll_(elemType=Quadrangle, xij=x, ans=y, nrow=nr, &
  ncol=nc, domainName="UNIT", cellOrder=[1_I4B, 1_I4B], &
  faceOrder=forder, edgeOrder=[1_I4B], cellOrient=[1_I4B, 1_I4B, 1_I4B], &
  faceOrient=forient, edgeOrient=[1_I4B])

CALL OK(nr == 2 .AND. nc == 4, "HierarchicalEvalAll_: UNIT quad sizes")
CALL OK(ABS(y(1, 1) - 1.0_DFP) < 1.0E-11_DFP, &
        "HierarchicalEvalAll_: UNIT quad, vertex 1 at (0, 0)")
CALL OK(ABS(y(2, 3) - 1.0_DFP) < 1.0E-11_DFP, &
        "HierarchicalEvalAll_: UNIT quad, vertex 3 at (1, 1)")
CALL OK(ABS(y(1, 3)) < 1.0E-11_DFP, &
        "HierarchicalEvalAll_: UNIT quad, vertex 3 at (0, 0)")
END PROGRAM main
