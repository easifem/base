!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Curl of a vector FEVariable in 2D

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE ElemshapeData_Method, ONLY: ALLOCATE
USE ElemshapeData_Method, ONLY: Curl
USE ElemshapeData_Method, ONLY: GetCurl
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
REAL(DFP) :: v(2, 4), vst(2, 4, 2)

CALL GetCell(2_I4B, cell)
DO ipt = 1, 2
  CALL GetSTCell(cell, tnode(:, ipt), stcell(ipt))
  ct(ipt) = DOT_PRODUCT(tnode(:, ipt), c)
END DO

! v = (x + 2 y, 5 x + y), curl v = 5 - 2 = 3
v(1, :) = x(1, :) + 2.0_DFP * x(2, :)
v(2, :) = 5.0_DFP * x(1, :) + x(2, :)
DO ipt = 1, 2
  vst(:, :, ipt) = c(ipt) * v
END DO

! Test 1: space values
BLOCK
  TYPE(FEVariable_) :: ans, ans0

  ans = Curl(obj=cell, val=NodalVariable(v, Vector, Space))
  CALL OK(ans%rank .EQ. fevaropt%scalar, "space: rank is scalar")
  CALL OK(ans%defineOn .EQ. fevaropt%quadrature, "space: on quadrature")
  CALL OK(ans%varType .EQ. fevaropt%space, "space: varType is space")
  CALL OK(ans%s(1) .EQ. 4, "space: shape [nips]")
  CALL OK(ALL(ABS(ans%val(1:4) - 3.0_DFP) .LT. tol), "space: curl v = 3")

  CALL GetCurl(obj=cell, ans=ans0, val=NodalVariable(v, Vector, Space))
  CALL OK(ALL(ans%val(1:4) .EQ. ans0%val(1:4)), "space: same as GetCurl")
END BLOCK

! Test 2: symmetric gradient, v = (x + 2 y, 2 x + 7 y)
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP) :: w(2, 4)

  w(1, :) = v(1, :)
  w(2, :) = 2.0_DFP * x(1, :) + 7.0_DFP * x(2, :)
  ans = Curl(obj=cell, val=NodalVariable(w, Vector, Space))
  CALL OK(ALL(ABS(ans%val(1:4)) .LT. tol), "gradient field: curl v = 0")
END BLOCK

! Test 3: constant values
BLOCK
  TYPE(FEVariable_) :: ans

  ans = Curl(obj=cell, &
             val=NodalVariable([1.0_DFP, 2.0_DFP], Vector, Constant))
  CALL OK(ans%s(1) .EQ. 4, "constant: shape")
  CALL OK(ALL(ans%val(1:4) .EQ. 0.0_DFP), "constant: zero")
END BLOCK

! Test 4: space-time values
BLOCK
  TYPE(FEVariable_) :: ans, val
  REAL(DFP), ALLOCATABLE :: r2(:, :)

  val = NodalVariable(vst, Vector, SpaceTime)
  ans = Curl(obj=stcell(2), val=val)
  CALL OK(ALL(ABS(ans%val(1:4) - 3.0_DFP * ct(2)) .LT. tol), &
          "one time point: values")

  ans = Curl(obj=stcell, val=val)
  CALL OK(ans%rank .EQ. fevaropt%scalar, "space-time: rank is scalar")
  CALL OK(ans%varType .EQ. fevaropt%spacetime, "space-time: varType")
  CALL OK(ALL(ans%s(1:2) .EQ. [4, 2]), "space-time: shape [nips, nipt]")
  r2 = Get(ans, Scalar, SpaceTime)
  CALL OK(ALL(ABS(r2(:, 1) - 3.0_DFP * ct(1)) .LT. tol), &
          "space-time: values at time point 1")
  CALL OK(ALL(ABS(r2(:, 2) - 3.0_DFP * ct(2)) .LT. tol), &
          "space-time: values at time point 2")
END BLOCK

! Test 5: different nips at each time point
BLOCK
  TYPE(FEVariable_) :: ans
  TYPE(ElemShapeData_) :: cell1
  TYPE(STElemShapeData_) :: stcell1(2)
  REAL(DFP), ALLOCATABLE :: r2(:, :)

  CALL GetCell(1_I4B, cell1)
  CALL GetSTCell(cell1, tnode(:, 1), stcell1(1))
  CALL GetSTCell(cell, tnode(:, 2), stcell1(2))

  ans = Curl(obj=stcell1, val=NodalVariable(v, Vector, Space))
  CALL OK(ALL(ans%s(1:2) .EQ. [4, 2]), "different nips: shape")
  r2 = Get(ans, Scalar, SpaceTime)
  CALL OK(ABS(r2(1, 1) - 3.0_DFP) .LT. tol .AND. &
          ALL(ABS(r2(:, 2) - 3.0_DFP) .LT. tol), "different nips: values")
  CALL OK(ALL(r2(2:4, 1) .EQ. 0.0_DFP), &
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
