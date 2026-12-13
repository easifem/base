!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: DiffusionFacetMatrix2_ with a tau on each side
!
! The face data is the same as in DiffusionFacetMatrix2__test_1.
! The face is x = 1, with y from 0 to 1, and normal (1, 0).
! G is the block of d/dx and Gt is the block of (1 + y) d/dx.
! Hm is the block of d/dy for the master trial functions.
! On the face, d/dy of the master shape functions is (0, -1, 1, 0).
! So Hm = [0 -1/2 1/2 0; 0 -1/2 1/2 0].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix2_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: g(2, 4), gt(2, 4), hm(2, 4)

CALL FaceData(master, slave, facet)
g = RESHAPE([-2.0_DFP, -1.0_DFP, 2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP, &
             -1.0_DFP, -2.0_DFP], [2, 4]) / 6.0_DFP
gt = RESHAPE([-5.0_DFP, -3.0_DFP, 5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP, &
              -3.0_DFP, -7.0_DFP], [2, 4]) / 12.0_DFP
hm = RESHAPE([0.0_DFP, 0.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, &
              0.0_DFP, 0.0_DFP], [2, 4]) / 2.0_DFP

! Test 1: scalar tau = 2 on the master, nodal tau on the slave
! The slave nodes are (1,0), (2,0), (2,1), (1,1), so tau = 1 + y.
BLOCK
  TYPE(FEVariable_) :: masterTau, slaveTau
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  masterTau = QuadratureVariable(2.0_DFP, Scalar, Constant)
  slaveTau = NodalVariable([1.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP], Scalar, &
                           Space)
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    masterTauRank=Scalar, slaveTau=slaveTau, slaveTauRank=Scalar, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "scalar tau: nrow, ncol")
  CALL OK(ALL(ABS(ans - ExpectedA(2.0_DFP * g, gt)) .LT. tol), &
          "scalar tau: exact matrix")
END BLOCK

! Test 2: the same scalar tau on both sides gives the matrix of a real tau
BLOCK
  TYPE(FEVariable_) :: tau
  REAL(DFP) :: ans(8, 8), ans1(8, 8)
  INTEGER(I4B) :: nrow, ncol

  tau = QuadratureVariable(3.0_DFP, Scalar, Constant)
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=tau, &
    masterTauRank=Scalar, slaveTau=tau, slaveTauRank=Scalar, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=[3.0_DFP, 3.0_DFP], &
    ans=ans1, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "two equal scalar tau: same as a real tau")
END BLOCK

! Test 3: a non-symmetric matrix tau on each side
! The flux is n_i tau_ij d/dx_j. With n = (1, 0), it uses the first row
! of tau. The master tau = [2 1; 0 3] gives 2 d/dx + d/dy.
! The slave tau = [3 0; 1 1] gives 3 d/dx.
BLOCK
  TYPE(FEVariable_) :: masterTau, slaveTau
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  masterTau = QuadratureVariable( &
              RESHAPE([2.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP], [2, 2]), &
              Matrix, Constant)
  slaveTau = QuadratureVariable( &
             RESHAPE([3.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2]), &
             Matrix, Constant)
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    masterTauRank=Matrix, slaveTau=slaveTau, slaveTauRank=Matrix, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "matrix tau: nrow, ncol")
  CALL OK(ALL(ABS(ans - ExpectedA(2.0_DFP * g + hm, 3.0_DFP * g)) &
              .LT. tol), "matrix tau: exact matrix")
END BLOCK

! Test 4: tau = 3 I on both sides gives the matrix of a real tau = 3
BLOCK
  TYPE(FEVariable_) :: tau
  REAL(DFP) :: ans(8, 8), ans1(8, 8)
  INTEGER(I4B) :: nrow, ncol

  tau = QuadratureVariable( &
        RESHAPE([3.0_DFP, 0.0_DFP, 0.0_DFP, 3.0_DFP], [2, 2]), &
        Matrix, Constant)
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=tau, &
    masterTauRank=Matrix, slaveTau=tau, slaveTauRank=Matrix, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=[3.0_DFP, 3.0_DFP], &
    ans=ans1, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "matrix tau = 3 I: same as a real tau")
END BLOCK

CONTAINS

! Places the face blocks into the 8 by 8 matrix.
! g1 holds the columns of the master trial functions.
! g2 holds the columns of the slave trial functions.
! The rows of g1 and g2 are the face test functions 1 - y and y.
! The master rows get 1/2 and the slave rows get -1/2.
FUNCTION ExpectedA(g1, g2) RESULT(ans)
  REAL(DFP), INTENT(IN) :: g1(2, 4), g2(2, 4)
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B), PARAMETER :: mf(2) = [2, 3], sf(2) = [5, 8]

  ans = 0.0_DFP
  ans(mf, 1:4) = 0.5_DFP * g1
  ans(mf, 5:8) = 0.5_DFP * g2
  ans(sf, 1:4) = -0.5_DFP * g1
  ans(sf, 5:8) = -0.5_DFP * g2
END FUNCTION ExpectedA

! Shape data of the master, the slave and the face x = 1
SUBROUTINE FaceData(masterSd, slaveSd, facetSd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: masterSd, slaveSd, facetSd
  REAL(DFP) :: y(2)
  INTEGER(I4B) :: ips

  y = 0.5_DFP * (1.0_DFP + [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP))

  ! Master nodes (0,0), (1,0), (1,1), (0,1)
  CALL CellData(masterSd)
  masterSd%N(2, :) = 1.0_DFP - y
  masterSd%N(3, :) = y
  DO ips = 1, 2
    masterSd%dNdXt(:, 1, ips) = [-(1.0_DFP - y(ips)), 1.0_DFP - y(ips), &
                                 y(ips), -y(ips)]
    masterSd%dNdXt(:, 2, ips) = [0.0_DFP, -1.0_DFP, 1.0_DFP, 0.0_DFP]
  END DO

  ! Slave nodes (1,0), (2,0), (2,1), (1,1)
  CALL CellData(slaveSd)
  slaveSd%N(1, :) = 1.0_DFP - y
  slaveSd%N(4, :) = y
  DO ips = 1, 2
    slaveSd%dNdXt(:, 1, ips) = [-(1.0_DFP - y(ips)), 1.0_DFP - y(ips), &
                                y(ips), -y(ips)]
    slaveSd%dNdXt(:, 2, ips) = [-1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]
  END DO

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
  ALLOCATE (esd%N(4, 2), esd%dNdXt(4, 2, 2))
  esd%N = 0.0_DFP
  esd%dNdXt = 0.0_DFP
END SUBROUTINE CellData

END PROGRAM main
