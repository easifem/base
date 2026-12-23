!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Curl of a vector FEVariable in 3D

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: ALLOCATE
USE ElemshapeData_Method, ONLY: Curl
USE ElemshapeData_Method, ONLY: LagrangeElemShapeData
USE ElemshapeData_Method, ONLY: Set
USE ElemshapeData_Method, ONLY: SetdNTdXt
USE ElemshapeData_Method, ONLY: SetJacobian
USE FEVariable_Method, ONLY: Get
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: refCoord(3, 8) = &
                        RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, &
                                 1.0_DFP, -1.0_DFP, -1.0_DFP, &
                                 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                 -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                 -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                                 1.0_DFP, -1.0_DFP, 1.0_DFP, &
                                 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                                 -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])
! a(i, j) = dv_i/dx_j of the linear field v = a x
REAL(DFP), PARAMETER :: a(3, 3) = RESHAPE([1.0_DFP, 2.0_DFP, 4.0_DFP, &
                                           8.0_DFP, 16.0_DFP, 32.0_DFP, &
                                           64.0_DFP, 128.0_DFP, 256.0_DFP], &
                                          [3, 3])
REAL(DFP), PARAMETER :: exact(3) = [a(3, 2) - a(2, 3), a(1, 3) - a(3, 1), &
                                    a(2, 1) - a(1, 2)]
TYPE(ElemShapeData_) :: cell
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: x(3, 8)
INTEGER(I4B) :: ii

! physical cell: box [0, 1] x [1, 3] x [-1, 3]
x(1, :) = 0.5_DFP * (1.0_DFP + refCoord(1, :))
x(2, :) = 2.0_DFP + refCoord(2, :)
x(3, :) = 1.0_DFP + 2.0_DFP * refCoord(3, :)

CALL QP_Initiate(obj=quad, elemType=Hexahedron8, domainName="BIUNIT", &
                 nips=[2], quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=quad, nsd=3, xidim=3, &
                           elemType=Hexahedron8, refelemCoord=refCoord, &
                           domainName="BIUNIT", order=1)
CALL Set(obj=cell, val=x, N=cell%N, dNdXi=cell%dNdXi)

! Test 1: linear field
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r2(:, :)
  REAL(DFP) :: v(3, 8)

  v = MATMUL(a, x)
  ans = Curl(obj=cell, val=NodalVariable(v, Vector, Space))
  CALL OK(ans%rank .EQ. fevaropt%vector, "linear: rank is vector")
  CALL OK(ans%defineOn .EQ. fevaropt%quadrature, "linear: on quadrature")
  CALL OK(ALL(ans%s(1:2) .EQ. [3, 8]), "linear: shape [3, nips]")
  r2 = Get(ans, Vector, Space)
  DO ii = 1, 3
    ! the values are up to 256, so the tolerance is relative
    CALL OK(ALL(ABS(r2(ii, :) - exact(ii)) .LT. 1.0E+3_DFP * tol), &
            "linear: component "//ToString(ii))
  END DO
END BLOCK

! Test 2: v = (y z, 2 x z, 3 x y), curl v = (x, -2 y, z)
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP), ALLOCATABLE :: r2(:, :)
  REAL(DFP) :: v(3, 8)

  v(1, :) = x(2, :) * x(3, :)
  v(2, :) = 2.0_DFP * x(1, :) * x(3, :)
  v(3, :) = 3.0_DFP * x(1, :) * x(2, :)
  ans = Curl(obj=cell, val=NodalVariable(v, Vector, Space))
  r2 = Get(ans, Vector, Space)
  CALL OK(ALL(ABS(r2(1, :) - cell%coord(1, :)) .LT. tol), &
          "bilinear: component 1 is x")
  CALL OK(ALL(ABS(r2(2, :) + 2.0_DFP * cell%coord(2, :)) .LT. tol), &
          "bilinear: component 2 is -2 y")
  CALL OK(ALL(ABS(r2(3, :) - cell%coord(3, :)) .LT. tol), &
          "bilinear: component 3 is z")
END BLOCK

! Test 3: gradient of x y z, curl v = 0
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP) :: v(3, 8)

  v(1, :) = x(2, :) * x(3, :)
  v(2, :) = x(1, :) * x(3, :)
  v(3, :) = x(1, :) * x(2, :)
  ans = Curl(obj=cell, val=NodalVariable(v, Vector, Space))
  CALL OK(ALL(ABS(ans%val(1:24)) .LT. tol), "gradient field: curl v = 0")
END BLOCK

! Test 4: all time points, space-time val = c(a) a x
BLOCK
  TYPE(FEVariable_) :: ans
  TYPE(STElemShapeData_) :: stcell(2)
  REAL(DFP), PARAMETER :: c(2) = [1.0_DFP, 3.0_DFP]
  REAL(DFP), PARAMETER :: T(2, 2) = RESHAPE([0.75_DFP, 0.25_DFP, &
                                             0.1_DFP, 0.9_DFP], [2, 2])
  REAL(DFP), ALLOCATABLE :: r3(:, :, :)
  REAL(DFP) :: vst(3, 8, 2), xst(3, 8, 2)
  INTEGER(I4B) :: ipt

  DO ipt = 1, 2
    xst(:, :, ipt) = x
    vst(:, :, ipt) = c(ipt) * MATMUL(a, x)
  END DO

  DO ipt = 1, 2
    CALL ALLOCATE (stcell(ipt), nsd=3, xidim=3, nns=8, nips=8, nnt=2)
    stcell(ipt)%T = T(:, ipt)
    stcell(ipt)%N = cell%N
    stcell(ipt)%dNdXi = cell%dNdXi
    CALL SetJacobian(obj=stcell(ipt), val=xst, dNdXi=cell%dNdXi, &
                     T=T(:, ipt))
    CALL SetdNTdXt(obj=stcell(ipt))
  END DO

  ans = Curl(obj=stcell, val=NodalVariable(vst, Vector, SpaceTime))
  CALL OK(ans%rank .EQ. fevaropt%vector, "space-time: rank is vector")
  CALL OK(ans%varType .EQ. fevaropt%spacetime, "space-time: varType")
  CALL OK(ALL(ans%s(1:3) .EQ. [3, 8, 2]), &
          "space-time: shape [3, nips, nipt]")
  r3 = Get(ans, Vector, SpaceTime)
  DO ipt = 1, 2
    DO ii = 1, 3
      r3(ii, :, ipt) = r3(ii, :, ipt) - &
                       DOT_PRODUCT(T(:, ipt), c) * exact(ii)
    END DO
  END DO
  CALL OK(ALL(ABS(r3) .LT. 1.0E+3_DFP * tol), "space-time: values")
END BLOCK


END PROGRAM main
