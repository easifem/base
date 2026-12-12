!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: DiffusionFacetMatrix2_ without tau and with a real tau
!
! The master cell is [0, 1] x [0, 1] and the slave cell is [1, 2] x [0, 1].
! They share the face x = 1, with y from 0 to 1, and normal (1, 0).
! Both cells are bilinear quadrangles.
! The shape data is built by hand at a 2-point Gauss rule of the face.
! On the face, d/dx of the four shape functions of each cell is
! (-(1 - y), 1 - y, y, -y).
! The face test functions are 1 - y and y on both sides.
! Integrating them against d/dx gives the block
! G = [-1/3 1/3 1/6 -1/6; -1/6 1/6 1/3 -1/3].
! With tau = 1 + y, the block is
! Gt = [-5/12 5/12 1/4 -1/4; -1/4 1/4 7/12 -7/12].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: g(2, 4), gt(2, 4), y(2)

CALL FaceData(master, slave, facet)
g = RESHAPE([-2.0_DFP, -1.0_DFP, 2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP, &
             -1.0_DFP, -2.0_DFP], [2, 4]) / 6.0_DFP
gt = RESHAPE([-5.0_DFP, -3.0_DFP, 5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP, &
              -3.0_DFP, -7.0_DFP], [2, 4]) / 12.0_DFP
y = 0.5_DFP * (1.0_DFP + [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP))

! Test 1: exact matrix and its size
BLOCK
  REAL(DFP) :: ans(10, 10)
  INTEGER(I4B) :: nrow, ncol

  ans = -1.0_DFP
  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "no tau: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:8, 1:8) - ExpectedA(g, g)) .LT. tol), &
          "no tau: exact matrix")
  CALL OK(ALL(ABS(ans(9:10, :) + 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, 9:10) + 1.0_DFP) .LT. tol), &
          "no tau: entries after nrow and ncol do not change")
END BLOCK

! Test 2: the continuous field u = x
! The average normal gradient is 1. So A U is the integral of the
! master test functions, and minus that of the slave test functions.
BLOCK
  REAL(DFP) :: ans(8, 8), u(8), rhs(8)
  INTEGER(I4B) :: nrow, ncol

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, ans=ans, nrow=nrow, ncol=ncol)

  u = [0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP, &
       1.0_DFP]
  rhs = 0.5_DFP * [0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP, -1.0_DFP, &
                   0.0_DFP, 0.0_DFP, -1.0_DFP]
  CALL OK(ALL(ABS(MATMUL(ans, u) - rhs) .LT. tol), &
          "no tau: u = x gives the face integral of the test functions")
END BLOCK

! Test 3: tau = 1 + y at the quadrature points
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL DiffusionFacetMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=1.0_DFP + y, ans=ans, &
    nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "real tau: nrow, ncol")
  CALL OK(ALL(ABS(ans - ExpectedA(gt, gt)) .LT. tol), &
          "real tau: exact matrix")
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
