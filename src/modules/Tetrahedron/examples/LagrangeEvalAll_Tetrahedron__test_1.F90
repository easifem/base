!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Checked example for TetrahedronInterpolationUtility.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE BaseType, ONLY: poly => TypePolynomialOpt
USE TetrahedronInterpolationUtility, ONLY: LagrangeEvalAll_Tetrahedron_
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP) :: nodes(3,4),points(3,4),y(4,4)
INTEGER(I4B) :: nr,nc

nodes = RefCoord_Tetrahedron("UNIT")
points = nodes
CALL LagrangeEvalAll_Tetrahedron_(order=1_I4B,x=points,xij=nodes, &
  basisType=poly%Monomial,refTetrahedron="UNIT",ans=y,nrow=nr,ncol=nc)
CALL OK(MAXVAL(ABS(SUM(y,DIM=2)-1.0_DFP)) &
  < 1.0E-11_DFP, "Partition of unity")
CALL OK(ABS(y(1,1)-1.0_DFP) < 1.0E-11_DFP .AND. &
  ABS(y(1,2)) < 1.0E-11_DFP, "Nodal delta property")
END PROGRAM main
