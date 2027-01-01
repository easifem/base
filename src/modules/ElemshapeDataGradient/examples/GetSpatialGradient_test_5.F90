!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Spatial gradient of a matrix FEVariable, with valRank

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: GetSpatialGradient
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE ElemShapeData_Method, ONLY: Set
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: quadCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                   1.0_DFP], [2, 4])
! physical cell: rectangle [0, 2] x [0, 1]
REAL(DFP), PARAMETER :: xcell(2, 4) = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
                                               0.0_DFP, 2.0_DFP, 1.0_DFP, &
                                               0.0_DFP, 1.0_DFP], [2, 4])
TYPE(ElemShapeData_) :: cell
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: m(3, 2, 4)

CALL QP_Initiate(obj=quad, elemType=Quadrangle4, domainName="BIUNIT", &
                 nips=[2], quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=quad, nsd=2, xidim=2, &
                           elemType=Quadrangle4, refelemCoord=quadCoord, &
                           domainName="BIUNIT", order=1)
CALL Set(obj=cell, val=xcell, N=cell%N, dNdXi=cell%dNdXi)

! matrix: M11 = x, M32 = 5 y, other entries zero
m = 0.0_DFP
m(1, 1, :) = xcell(1, :)
m(3, 2, :) = 5.0_DFP * xcell(2, :)

! Test 1: space val
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :), ans0(:, :, :, :)

  CALL GetSpatialGradient(obj=cell, ans=ans, &
                          val=NodalVariable(m, Matrix, Space), &
                          valRank=Matrix)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2, 2, 4]), &
          "space: ans(nrow, ncol, nsd, nips)")
  CALL OK(ALL(ABS(ans(1, 1, 1, :) - 1.0_DFP) .LT. tol), &
          "space: dM11/dx = 1")
  CALL OK(ALL(ABS(ans(3, 2, 2, :) - 5.0_DFP) .LT. tol), &
          "space: dM32/dy = 5")

  CALL GetSpatialGradient(obj=cell, ans=ans0, &
                          val=NodalVariable(m, Matrix, Space))
  CALL OK(ALL(ABS(ans - ans0) .LT. tol), "space: same without valRank")
END BLOCK

! Test 2: constant val gives zero
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  CALL GetSpatialGradient(obj=cell, ans=ans, &
                          val=NodalVariable(m(:, :, 3), Matrix, Constant), &
                          valRank=Matrix)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2, 2, 4]), &
          "constant: ans(nrow, ncol, nsd, nips)")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "constant: zero")
END BLOCK

END PROGRAM main
