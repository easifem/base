!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Nitsche matrix of the full traction with varying lambda and mu
!
! The Lame parameters are FEVariable_ objects that vary in space or in
! space and time. A space-time variable needs STElemShapeData_, which
! holds the time shape functions T. The result must be the sum over the
! coordinate axes e of the evec overloads, with lambda and mu given at
! the quadrature points.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE ElasticNitscheMatrix_Method, ONLY: ElasticNitscheMatrix
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nsd = 2, nns = 3, nips = 2, nnt = 2
TYPE(STElemShapeData_) :: elem
! nodal values at the time nodes, size (nns, nnt)
REAL(DFP) :: lamst(nns, nnt), must(nns, nnt)

CALL MakeElem(elem)
lamst = RESHAPE([1.0_DFP, 2.0_DFP, 4.0_DFP, &
                 3.0_DFP, 5.0_DFP, 0.5_DFP], [nns, nnt])
must = RESHAPE([2.0_DFP, 0.5_DFP, 1.0_DFP, &
                6.0_DFP, 1.5_DFP, 3.0_DFP], [nns, nnt])

! Test 1: nodal values in space and time
BLOCK
  REAL(DFP) :: lamq(nips), muq(nips)
  TYPE(FEVariable_) :: lamVar, muVar

  lamVar = NodalVariable(lamst, Scalar, SpaceTime)
  muVar = NodalVariable(must, Scalar, SpaceTime)
  lamq = MATMUL(MATMUL(lamst, elem%T), elem%N)
  muq = MATMUL(MATMUL(must, elem%T), elem%N)
  CALL CheckAns(lamVar, muVar, lamq, muq, "space-time")
END BLOCK

! Test 2: nodal values in space
BLOCK
  REAL(DFP) :: lamq(nips), muq(nips)
  TYPE(FEVariable_) :: lamVar, muVar

  lamVar = NodalVariable(lamst(:, 1), Scalar, Space)
  muVar = NodalVariable(must(:, 1), Scalar, Space)
  lamq = MATMUL(lamst(:, 1), elem%N)
  muq = MATMUL(must(:, 1), elem%N)
  CALL CheckAns(lamVar, muVar, lamq, muq, "space, nodal")
END BLOCK

! Test 3: values at the quadrature points
BLOCK
  REAL(DFP) :: lamq(nips), muq(nips)
  TYPE(FEVariable_) :: lamVar, muVar

  lamq = [2.0_DFP, 7.0_DFP]
  muq = [3.0_DFP, 0.5_DFP]
  lamVar = QuadratureVariable(lamq, Scalar, Space)
  muVar = QuadratureVariable(muq, Scalar, Space)
  CALL CheckAns(lamVar, muVar, lamq, muq, "space, quadrature")
END BLOCK

CONTAINS

!> Compares the isNoSlip overload with the sum of the evec overloads
SUBROUTINE CheckAns(lamVar, muVar, lamq, muq, label)
  TYPE(FEVariable_), INTENT(IN) :: lamVar
  !! first Lame parameter
  TYPE(FEVariable_), INTENT(IN) :: muVar
  !! second Lame parameter
  REAL(DFP), INTENT(IN) :: lamq(:)
  !! lambda at the quadrature points
  REAL(DFP), INTENT(IN) :: muq(:)
  !! mu at the quadrature points
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  REAL(DFP), ALLOCATABLE :: ans(:, :), ref(:, :)
  LOGICAL :: isok

  ref = ElasticNitscheMatrix(test=elem, trial=elem, lambda=lamq, &
                             mu=muq, evec=[1.0_DFP, 0.0_DFP])
  ref = ref + ElasticNitscheMatrix(test=elem, trial=elem, lambda=lamq, &
                                   mu=muq, evec=[0.0_DFP, 1.0_DFP])
  ans = ElasticNitscheMatrix(test=elem, trial=elem, lambda=lamVar, &
                             mu=muVar, isNoSlip=.TRUE.)

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (isok) CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

!> Space-time shape data on a boundary at one time point
SUBROUTINE MakeElem(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj
  !! shape data, set by hand

  obj%nsd = nsd
  obj%xidim = 1
  obj%nns = nns
  obj%nips = nips
  obj%nnt = nnt
  obj%T = [0.25_DFP, 0.75_DFP]
  obj%N = RESHAPE([0.5_DFP, 0.3_DFP, 0.2_DFP, &
                   0.1_DFP, 0.6_DFP, 0.3_DFP], [nns, nips])
  ALLOCATE (obj%dNdXt(nns, nsd, nips))
  obj%dNdXt(:, :, 1) = RESHAPE([-1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                -1.0_DFP, 0.0_DFP, 1.0_DFP], [nns, nsd])
  obj%dNdXt(:, :, 2) = 2.0_DFP * obj%dNdXt(:, :, 1)
  obj%ws = [0.5_DFP, 0.25_DFP]
  obj%js = [2.0_DFP, 2.0_DFP]
  obj%thickness = [1.0_DFP, 1.0_DFP]
  obj%normal = RESHAPE([0.6_DFP, 0.8_DFP, 0.0_DFP, &
                        -0.8_DFP, 0.6_DFP, 0.0_DFP], [3, nips])
END SUBROUTINE MakeElem

END PROGRAM main
