!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Function form of the interpolation at all time points

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE ElemshapeData_Method, ONLY: ALLOCATE
USE ElemshapeData_Method, ONLY: GetInterpolation
USE ElemshapeData_Method, ONLY: Interpolation
USE ElemshapeData_Method, ONLY: LagrangeElemShapeData
USE ElemshapeData_Method, ONLY: Set
USE ElemshapeData_Method, ONLY: SetdNTdXt
USE ElemshapeData_Method, ONLY: SetJacobian
USE FEVariable_Method, ONLY: Get
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: refCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                  1.0_DFP], [2, 4])
! physical cell: a quadrangle with no parallel sides
REAL(DFP), PARAMETER :: x(2, 4) = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
                                           0.2_DFP, 2.5_DFP, 1.5_DFP, &
                                           -0.1_DFP, 1.0_DFP], [2, 4])
! values at time node a are multiplied by c(a), so at time point ipt they
! are multiplied by ct(ipt) = SUM_a T(a) c(a)
REAL(DFP), PARAMETER :: c(2) = [1.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: tnode(2, 2) = RESHAPE([0.75_DFP, 0.25_DFP, &
                                               0.1_DFP, 0.9_DFP], [2, 2])
TYPE(ElemShapeData_) :: cell
TYPE(STElemShapeData_) :: stcell(2)
REAL(DFP) :: ct(2)
INTEGER(I4B) :: ipt
REAL(DFP) :: u(4), ust(4, 2), vst(2, 4, 2), mst(2, 2, 4, 2)

CALL GetCell(2_I4B, cell)
DO ipt = 1, 2
  CALL GetSTCell(cell, tnode(:, ipt), stcell(ipt))
  ct(ipt) = DOT_PRODUCT(tnode(:, ipt), c)
END DO

u = 2.0_DFP * x(1, :) + 3.0_DFP * x(2, :)
DO ipt = 1, 2
  ust(:, ipt) = c(ipt) * u
  vst(1, :, ipt) = c(ipt) * u
  vst(2, :, ipt) = 5.0_DFP
  mst(1, :, :, ipt) = c(ipt) * x
  mst(2, :, :, ipt) = 0.0_DFP
END DO

! Test 1: scalar, u = ct (2 x + 3 y)
BLOCK
  TYPE(FEVariable_) :: ans, ans0, val
  REAL(DFP), ALLOCATABLE :: r2(:, :)

  val = NodalVariable(ust, Scalar, SpaceTime)
  ans = Interpolation(obj=stcell, val=val)
  CALL OK(ans%rank .EQ. fevaropt%scalar, "scalar: rank")
  CALL OK(ans%defineOn .EQ. fevaropt%quadrature, "scalar: on quadrature")
  CALL OK(ans%varType .EQ. fevaropt%spacetime, "scalar: varType")
  CALL OK(ALL(ans%s(1:2) .EQ. [4, 2]), "scalar: shape [nips, nipt]")
  r2 = Get(ans, Scalar, SpaceTime)
  DO ipt = 1, 2
    r2(:, ipt) = r2(:, ipt) - ct(ipt) * &
                 (2.0_DFP * cell%coord(1, :) + 3.0_DFP * cell%coord(2, :))
  END DO
  CALL OK(ALL(ABS(r2) .LT. tol), "scalar: values")

  CALL GetInterpolation(obj=stcell, ans=ans0, val=val)
  CALL OK(ALL(ans%val(1:8) .EQ. ans0%val(1:8)), &
          "scalar: same as GetInterpolation")
END BLOCK

! Test 2: vector
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r3(:, :, :)

  ans = Interpolation(obj=stcell, val=NodalVariable(vst, Vector, SpaceTime))
  CALL OK(ans%rank .EQ. fevaropt%vector, "vector: rank")
  CALL OK(ALL(ans%s(1:3) .EQ. [2, 4, 2]), "vector: shape [2, nips, nipt]")
  r3 = Get(ans, Vector, SpaceTime)
  CALL OK(ALL(ABS(r3(2, :, :) - 5.0_DFP) .LT. tol), "vector: v2 = 5")
END BLOCK

! Test 3: matrix
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r4(:, :, :, :)

  ans = Interpolation(obj=stcell, val=NodalVariable(mst, Matrix, SpaceTime))
  CALL OK(ans%rank .EQ. fevaropt%matrix, "matrix: rank")
  CALL OK(ALL(ans%s(1:4) .EQ. [2, 2, 4, 2]), "matrix: shape")
  r4 = Get(ans, Matrix, SpaceTime)
  CALL OK(ALL(ABS(r4(1, :, :, 2) - ct(2) * cell%coord(1:2, :)) .LT. tol), &
          "matrix: first row is ct x")
END BLOCK

! Test 4: space and constant val, the same at each time point
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r2(:, :)

  ans = Interpolation(obj=stcell, val=NodalVariable(u, Scalar, Space))
  r2 = Get(ans, Scalar, SpaceTime)
  CALL OK(ALL(ABS(r2(:, 1) - r2(:, 2)) .LT. tol), &
          "space: same at each time point")
  CALL OK(ALL(ABS(r2(:, 1) - 2.0_DFP * cell%coord(1, :) &
                  - 3.0_DFP * cell%coord(2, :)) .LT. tol), "space: values")

  ans = Interpolation(obj=stcell, &
                      val=NodalVariable(7.0_DFP, Scalar, Constant))
  CALL OK(ALL(ABS(ans%val(1:8) - 7.0_DFP) .LT. tol), "constant: values")
END BLOCK


CONTAINS

! Shape data of the cell with n x n quadrature points
SUBROUTINE GetCell(n, ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of quadrature points in each direction
  TYPE(ElemShapeData_), INTENT(INOUT) :: ans
  !! shape data of the cell
  TYPE(QuadraturePoint_) :: quad

  CALL QP_Initiate(obj=quad, elemType=Quadrangle4, domainName="BIUNIT", &
                   nips=[n], quadratureType=qpopt%GaussLegendre)
  CALL LagrangeElemShapeData(obj=ans, quad=quad, nsd=2, xidim=2, &
                             elemType=Quadrangle4, refelemCoord=refCoord, &
                             domainName="BIUNIT", order=1)
  CALL Set(obj=ans, val=x, N=ans%N, dNdXi=ans%dNdXi)
END SUBROUTINE GetCell

! Space-time shape data of a cell that does not move
SUBROUTINE GetSTCell(cell, T, ans)
  TYPE(ElemShapeData_), INTENT(IN) :: cell
  !! shape data of the cell
  REAL(DFP), INTENT(IN) :: T(2)
  !! time shape functions
  TYPE(STElemShapeData_), INTENT(INOUT) :: ans
  !! space-time shape data
  REAL(DFP) :: xst(2, 4, 2)

  xst(:, :, 1) = x
  xst(:, :, 2) = x
  CALL ALLOCATE (ans, nsd=2, xidim=2, nns=4, nips=cell%nips, nnt=2)
  ans%T = T
  ans%N = cell%N
  ans%dNdXi = cell%dNdXi
  ans%dNdXt = cell%dNdXt
  ans%coord = cell%coord
  CALL SetJacobian(obj=ans, val=xst, dNdXi=cell%dNdXi, T=T)
  CALL SetdNTdXt(obj=ans)
END SUBROUTINE GetSTCell

END PROGRAM main
