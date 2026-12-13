!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: DiffusionFacetMatrix1_ with a tau on each side
!
! The face data is the same as in DiffusionFacetMatrix1__test_1.
! The face is x = 1, with y from 0 to 1.
! The master has tau = 2. The slave has tau = 1 + y.
! The columns of the master carry 2 m.
! The columns of the slave carry mt = [5/12 1/4; 1/4 7/12].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix1_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: m(2, 2), mt(2, 2)

CALL FaceData(master, slave, facet)
m = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
mt = RESHAPE([5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP], [2, 2]) / 12.0_DFP

! Test 1: constant tau on the master, nodal tau on the slave
! The slave nodes are (1,0), (2,0), (2,1), (1,1), so tau = 1 + y.
BLOCK
  TYPE(FEVariable_) :: masterTau, slaveTau
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  masterTau = QuadratureVariable(2.0_DFP, Scalar, Constant)
  slaveTau = NodalVariable([1.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP], Scalar, &
                           Space)
  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    masterTauRank=Scalar, slaveTau=slaveTau, slaveTauRank=Scalar, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "two tau: nrow, ncol")
  CALL OK(ALL(ABS(ans - Expected(2.0_DFP * m, mt, 2.0_DFP * m, mt)) &
              .LT. tol), "two tau: exact matrix")
  CALL OK(ABS(ans(2, 5) - ans(5, 2)) .GT. 0.1_DFP, &
          "two tau: not symmetric")
END BLOCK

! Test 2: the same tau on both sides gives the matrix of a real tau
BLOCK
  TYPE(FEVariable_) :: tau
  REAL(DFP) :: ans(8, 8), ans1(8, 8)
  INTEGER(I4B) :: nrow, ncol

  tau = QuadratureVariable(3.0_DFP, Scalar, Constant)
  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=tau, &
    masterTauRank=Scalar, slaveTau=tau, slaveTauRank=Scalar, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=[3.0_DFP, 3.0_DFP], &
    ans=ans1, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "two equal tau: same as a real tau")
END BLOCK

CONTAINS

! Places the 2 by 2 face blocks into the 8 by 8 matrix.
! The off-diagonal blocks get a minus sign.
FUNCTION Expected(mm, ms, sm, ss) RESULT(ans)
  REAL(DFP), INTENT(IN) :: mm(2, 2), ms(2, 2), sm(2, 2), ss(2, 2)
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B), PARAMETER :: mf(2) = [2, 3], sf(2) = [5, 8]

  ans = 0.0_DFP
  ans(mf, mf) = mm
  ans(mf, sf) = -ms
  ans(sf, mf) = -sm
  ans(sf, sf) = ss
END FUNCTION Expected

! Shape data of the master, the slave and the face x = 1
SUBROUTINE FaceData(masterSd, slaveSd, facetSd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: masterSd, slaveSd, facetSd
  REAL(DFP) :: y(2)

  y = 0.5_DFP * (1.0_DFP + [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP))

  CALL CellData(masterSd)
  masterSd%N(2, :) = 1.0_DFP - y
  masterSd%N(3, :) = y

  CALL CellData(slaveSd)
  slaveSd%N(1, :) = 1.0_DFP - y
  slaveSd%N(4, :) = y

  facetSd%nsd = 2
  facetSd%xidim = 1
  facetSd%nns = 2
  facetSd%nips = 2
  ALLOCATE (facetSd%ws(2), facetSd%js(2), facetSd%thickness(2), &
            facetSd%normal(3, 2))
  facetSd%ws = 1.0_DFP
  facetSd%js = 0.5_DFP
  facetSd%thickness = 1.0_DFP
  facetSd%normal = 0.0_DFP
  facetSd%normal(1, :) = 1.0_DFP
END SUBROUTINE FaceData

! Bilinear quadrangle with all shape functions zero
SUBROUTINE CellData(esd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd

  esd%nsd = 2
  esd%xidim = 2
  esd%nns = 4
  esd%nips = 2
  ALLOCATE (esd%N(4, 2))
  esd%N = 0.0_DFP
END SUBROUTINE CellData

END PROGRAM main
