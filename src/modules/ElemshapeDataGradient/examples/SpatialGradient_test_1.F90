!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Spatial gradient of a FEVariable as a FEVariable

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
USE ElemshapeData_Method, ONLY: GetSpatialGradient
USE ElemshapeData_Method, ONLY: LagrangeElemShapeData
USE ElemshapeData_Method, ONLY: Set
USE ElemshapeData_Method, ONLY: SetdNTdXt
USE ElemshapeData_Method, ONLY: SetJacobian
USE ElemshapeData_Method, ONLY: SpatialGradient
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
REAL(DFP) :: u(4), v(2, 4), ust(4, 2), vst(2, 4, 2), g(2, 2)

CALL GetCell(2_I4B, cell)
DO ipt = 1, 2
  CALL GetSTCell(cell, tnode(:, ipt), stcell(ipt))
  ct(ipt) = DOT_PRODUCT(tnode(:, ipt), c)
END DO

! u = 2 x + 3 y, v = (x + 2 y, 3 x + 4 y), g(i, j) = dv_i/dx_j
u = 2.0_DFP * x(1, :) + 3.0_DFP * x(2, :)
g = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
v = MATMUL(g, x)
DO ipt = 1, 2
  ust(:, ipt) = c(ipt) * u
  vst(:, :, ipt) = c(ipt) * v
END DO

! Test 1: scalar in space
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r2(:, :), r2a(:, :)

  ans = SpatialGradient(obj=cell, val=NodalVariable(u, Scalar, Space))
  CALL OK(ans%rank .EQ. fevaropt%vector, "scalar: rank is vector")
  CALL OK(ans%defineOn .EQ. fevaropt%quadrature, "scalar: on quadrature")
  CALL OK(ans%varType .EQ. fevaropt%space, "scalar: varType is space")
  CALL OK(ALL(ans%s(1:2) .EQ. [2, 4]), "scalar: shape [nsd, nips]")
  r2 = Get(ans, Vector, Space)
  CALL OK(ALL(ABS(r2(1, :) - 2.0_DFP) .LT. tol), "scalar: du/dx = 2")
  CALL OK(ALL(ABS(r2(2, :) - 3.0_DFP) .LT. tol), "scalar: du/dy = 3")

  CALL GetSpatialGradient(obj=cell, ans=r2a, val=u)
  CALL OK(ALL(ABS(r2 - r2a) .LT. tol), "scalar: same as the array form")
END BLOCK

! Test 2: vector in space
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r3(:, :, :)
  INTEGER(I4B) :: ips

  ans = SpatialGradient(obj=cell, val=NodalVariable(v, Vector, Space))
  CALL OK(ans%rank .EQ. fevaropt%matrix, "vector: rank is matrix")
  CALL OK(ALL(ans%s(1:3) .EQ. [2, 2, 4]), "vector: shape [2, nsd, nips]")
  r3 = Get(ans, Matrix, Space)
  DO ips = 1, 4
    r3(:, :, ips) = r3(:, :, ips) - g
  END DO
  CALL OK(ALL(ABS(r3) .LT. tol), "vector: ans(i, j) = dv_i/dx_j")
END BLOCK

! Test 3: vector with three components in 2D
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r3(:, :, :)
  REAL(DFP) :: v3(3, 4)

  v3(1:2, :) = v
  v3(3, :) = 7.0_DFP * x(2, :)
  ans = SpatialGradient(obj=cell, val=NodalVariable(v3, Vector, Space))
  CALL OK(ALL(ans%s(1:3) .EQ. [3, 2, 4]), "3 components: shape")
  r3 = Get(ans, Matrix, Space)
  CALL OK(ALL(ABS(r3(3, 1, :)) .LT. tol), "3 components: dv3/dx = 0")
  CALL OK(ALL(ABS(r3(3, 2, :) - 7.0_DFP) .LT. tol), &
          "3 components: dv3/dy = 7")
END BLOCK

! Test 4: constant values give zero, also when ans is used again
BLOCK
  TYPE(FEVariable_) :: ans

  CALL GetSpatialGradient(obj=cell, ans=ans, &
                          val=NodalVariable(v, Vector, Space))
  CALL GetSpatialGradient(obj=cell, ans=ans, &
                          val=NodalVariable(5.0_DFP, Scalar, Constant))
  CALL OK(ans%rank .EQ. fevaropt%vector, "constant: rank is vector")
  CALL OK(ALL(ans%s(1:2) .EQ. [2, 4]), "constant: shape")
  CALL OK(ALL(ans%val(1:8) .EQ. 0.0_DFP), "constant: zero")
END BLOCK

! Test 5: space-time scalar, one time point and all time points
BLOCK
  TYPE(FEVariable_) :: ans, val
  REAL(DFP), ALLOCATABLE :: r2(:, :), r3(:, :, :)

  val = NodalVariable(ust, Scalar, SpaceTime)
  ans = SpatialGradient(obj=stcell(2), val=val)
  r2 = Get(ans, Vector, Space)
  CALL OK(ALL(ABS(r2(1, :) - 2.0_DFP * ct(2)) .LT. tol), &
          "one time point: du/dx")

  ans = SpatialGradient(obj=stcell, val=val)
  CALL OK(ans%rank .EQ. fevaropt%vector, "space-time scalar: rank")
  CALL OK(ans%varType .EQ. fevaropt%spacetime, "space-time scalar: varType")
  CALL OK(ALL(ans%s(1:3) .EQ. [2, 4, 2]), "space-time scalar: shape")
  r3 = Get(ans, Vector, SpaceTime)
  DO ipt = 1, 2
    r3(1, :, ipt) = r3(1, :, ipt) - 2.0_DFP * ct(ipt)
    r3(2, :, ipt) = r3(2, :, ipt) - 3.0_DFP * ct(ipt)
  END DO
  CALL OK(ALL(ABS(r3) .LT. tol), "space-time scalar: values")

  ! a space-only obj has no dNTdXt
  ans = SpatialGradient(obj=cell, val=val)
  CALL OK(ALL(ans%val(1:8) .EQ. 0.0_DFP), &
          "space-time val with a space-only obj: zero")
END BLOCK

! Test 6: space-time vector
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r4(:, :, :, :)
  INTEGER(I4B) :: ips

  ans = SpatialGradient(obj=stcell, &
                        val=NodalVariable(vst, Vector, SpaceTime))
  CALL OK(ans%rank .EQ. fevaropt%matrix, "space-time vector: rank")
  CALL OK(ALL(ans%s(1:4) .EQ. [2, 2, 4, 2]), "space-time vector: shape")
  r4 = Get(ans, Matrix, SpaceTime)
  DO ipt = 1, 2
    DO ips = 1, 4
      r4(:, :, ips, ipt) = r4(:, :, ips, ipt) - ct(ipt) * g
    END DO
  END DO
  CALL OK(ALL(ABS(r4) .LT. tol), "space-time vector: values")
END BLOCK

! Test 7: space val at all time points, with a different nips
BLOCK
  TYPE(FEVariable_) :: ans
  TYPE(ElemShapeData_) :: cell1
  TYPE(STElemShapeData_) :: stcell1(2)
  REAL(DFP), ALLOCATABLE :: r3(:, :, :)

  CALL GetCell(1_I4B, cell1)
  CALL GetSTCell(cell1, tnode(:, 1), stcell1(1))
  CALL GetSTCell(cell, tnode(:, 2), stcell1(2))

  ans = SpatialGradient(obj=stcell1, val=NodalVariable(u, Scalar, Space))
  CALL OK(ALL(ans%s(1:3) .EQ. [2, 4, 2]), &
          "different nips: shape has the largest nips")
  r3 = Get(ans, Vector, SpaceTime)
  CALL OK(ALL(ABS(r3(2, 1:1, 1) - 3.0_DFP) .LT. tol) .AND. &
          ALL(ABS(r3(2, :, 2) - 3.0_DFP) .LT. tol), &
          "different nips: du/dy = 3")
  CALL OK(ALL(r3(:, 2:4, 1) .EQ. 0.0_DFP), &
          "different nips: missing points are zero")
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
