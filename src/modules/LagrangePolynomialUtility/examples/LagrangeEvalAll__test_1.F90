!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the nodal Lagrange basis.

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: LGT
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: nodes(1, 3)
REAL(DFP) :: y(3, 3)
INTEGER(I4B) :: nr, nc
REAL(DFP) :: coeff(3, 3)
LOGICAL(LGT) :: firstCall
REAL(DFP) :: points(1, 3)

nodes(1, :) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
firstCall = .TRUE.
coeff = 0.0_DFP
points = nodes
CALL LagrangeEvalAll_(order=2_I4B, elemType=Line, x=points, xij=nodes, &
  domainName="BIUNIT", coeff=coeff, firstCall=firstCall, &
  basisType=poly%Monomial, &
  ans=y, nrow=nr, ncol=nc)
CALL OK(MAXVAL(ABS(y-RESHAPE( &
  [1.0_DFP, 0.0_DFP, 0.0_DFP, &
  0.0_DFP, 1.0_DFP, 0.0_DFP, &
  0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 3]))) < 1.0E-10_DFP, &
  "Nodal interpolation identity")
END PROGRAM main
