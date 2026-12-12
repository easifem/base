!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: DiffusionFacetMatrix1_ without a coefficient
!
! The master cell is [0, 1] x [0, 1] and the slave cell is [1, 2] x [0, 1].
! They share the face x = 1. Both cells are bilinear quadrangles.
! The shape data is built by hand at a 2-point Gauss rule of the face.
! On the face, only nodes 2 and 3 of the master are nonzero.
! On the face, only nodes 1 and 4 of the slave are nonzero.
! The face mass matrix of these two nodes is m = 1/6 [2 1; 1 2].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix1_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: m(2, 2)

CALL FaceData(master, slave, facet)
m = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP

! Test 1: exact matrix and its size
BLOCK
  REAL(DFP) :: ans(10, 10)
  INTEGER(I4B) :: nrow, ncol

  ans = -1.0_DFP
  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "no tau: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:8, 1:8) - Expected(m, m, m, m)) .LT. tol), &
          "no tau: exact matrix")
  CALL OK(ALL(ABS(ans(9:10, :) + 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, 9:10) + 1.0_DFP) .LT. tol), &
          "no tau: entries after nrow and ncol do not change")
END BLOCK

! Test 2: a constant field has no jump, and the matrix is symmetric
BLOCK
  REAL(DFP) :: ans(8, 8), ones(8)
  INTEGER(I4B) :: nrow, ncol

  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, ans=ans, nrow=nrow, ncol=ncol)

  ones = 1.0_DFP
  CALL OK(ALL(ABS(MATMUL(ans, ones)) .LT. tol), &
          "no tau: constant field gives zero")
  CALL OK(ALL(ABS(ans - TRANSPOSE(ans)) .LT. tol), "no tau: symmetric")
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
