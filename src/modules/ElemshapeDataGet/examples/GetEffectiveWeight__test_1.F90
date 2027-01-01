!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Effective weights and measure of a cell
!
! The cell is the rectangle [0, 2] x [0, 1], mapped from the biunit
! square with a 2 x 2 Gauss-Legendre rule. The Jacobian determinant is
! 0.5 and each weight is 1, so each effective weight is 0.5 and their
! sum, the area, is 2.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE ElemShapeData_Method, ONLY: GetEffectiveWeight_
USE ElemShapeData_Method, ONLY: GetSumEffectiveWeight
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE ElemShapeData_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: quadCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                   1.0_DFP], [2, 4])
REAL(DFP), PARAMETER :: xcell(2, 4) = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
                                               0.0_DFP, 2.0_DFP, 1.0_DFP, &
                                               0.0_DFP, 1.0_DFP], [2, 4])
TYPE(ElemShapeData_) :: cell
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: ans(10)
INTEGER(I4B) :: tsize

CALL QP_Initiate(obj=quad, elemType=Quadrangle4, domainName="BIUNIT", &
                 nips=[2], quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=quad, nsd=2, xidim=2, &
                           elemType=Quadrangle4, refelemCoord=quadCoord, &
                           domainName="BIUNIT", order=1)
CALL Set(obj=cell, val=xcell, N=cell%N, dNdXi=cell%dNdXi)

! Test 1: effective weight of each point
CALL GetEffectiveWeight_(obj=cell, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 4, "GetEffectiveWeight_: tsize is nips")
CALL OK(ALL(ABS(ans(1:tsize) - 0.5_DFP) .LT. tol), &
        "GetEffectiveWeight_: each weight is 0.5")

! Test 2: sum of the effective weights is the area
CALL OK(ABS(GetSumEffectiveWeight(cell) - 2.0_DFP) .LT. tol, &
        "GetSumEffectiveWeight: area is 2")

END PROGRAM main
