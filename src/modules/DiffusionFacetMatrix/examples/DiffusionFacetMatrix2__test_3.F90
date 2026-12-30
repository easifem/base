!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: DiffusionFacetMatrix2_ with a real tau of each side
!
! The face data is the same as in DiffusionFacetMatrix2__test_1.
! The face is x = 1, with y from 0 to 1, and normal (1, 0).
! G is the block of d/dx and Gt is the block of (1 + y) d/dx.
! The master tau is 1 + y and the slave tau is 2 at the face points.
! So the master columns hold Gt/2 and the slave columns hold 2 G/2.
!
! - Test 1: exact matrix from the shape data of the cells and the face.
! - Test 2: the same matrix as with quadrature FEVariable_.
! - Test 3: exact matrix from JumpFEWorkData_. The facet data of the slave
!   is not allocated, because the method does not use it.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: JumpFEWorkData_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix2_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: old = 99.0_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: g(2, 4), gt(2, 4), masterTau(2), slaveTau(2), ref(8, 8)

CALL FaceData(master, slave, facet)
g = RESHAPE([-2.0_DFP, -1.0_DFP, 2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP, &
             -1.0_DFP, -2.0_DFP], [2, 4]) / 6.0_DFP
gt = RESHAPE([-5.0_DFP, -3.0_DFP, 5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP, &
              -3.0_DFP, -7.0_DFP], [2, 4]) / 12.0_DFP
ref = ExpectedA(gt, 2.0_DFP * g)

! On the face, y is the shape function of the master node (1,1)
masterTau = 1.0_DFP + master%N(3, :)
slaveTau = 2.0_DFP

! Test 1: exact matrix, and ans outside nrow and ncol is unchanged
BLOCK
  REAL(DFP) :: ans(9, 9)
  INTEGER(I4B) :: nrow, ncol

  ans = old
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    slaveTau=slaveTau, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "real tau: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:8, 1:8) - ref) .LT. tol), "real tau: exact matrix")
  CALL OK(ALL(ans(9, :) .EQ. old) .AND. ALL(ans(:, 9) .EQ. old), &
          "real tau: values outside nrow and ncol are unchanged")
END BLOCK

! Test 2: the same values as quadrature FEVariable_
BLOCK
  TYPE(FEVariable_) :: masterVar, slaveVar
  REAL(DFP) :: ans(8, 8), ans1(8, 8)
  INTEGER(I4B) :: nrow, ncol

  masterVar = QuadratureVariable(masterTau, Scalar, Space)
  slaveVar = QuadratureVariable(slaveTau, Scalar, Space)
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterVar, &
    masterTauRank=Scalar, slaveTau=slaveVar, slaveTauRank=Scalar, &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    slaveTau=slaveTau, ans=ans1, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "real tau: same as quadrature FEVariable_")
END BLOCK

! Test 3: the face data in JumpFEWorkData_
BLOCK
  TYPE(JumpFEWorkData_) :: obj
  REAL(DFP) :: ans(8, 8), ans1(8, 8)
  INTEGER(I4B) :: nrow, ncol

  obj%master%elemsd = master
  obj%slave%elemsd = slave
  obj%master%facetElemsd = facet
  CALL DiffusionFacetMatrix2_( &
    obj=obj, masterTau=masterTau, slaveTau=slaveTau, ans=ans, nrow=nrow, &
    ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "JumpFEWorkData_: nrow, ncol")
  CALL OK(ALL(ABS(ans - ref) .LT. tol), "JumpFEWorkData_: exact matrix")

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterTau, &
    slaveTau=slaveTau, ans=ans1, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "JumpFEWorkData_: same as the shape data method")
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
