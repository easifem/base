!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: DiffusionFacetMatrix1_ with tau at the quadrature points
!
! The face data is the same as in DiffusionFacetMatrix1__test_1.
! The face is x = 1, with y from 0 to 1.
! With tau = 1 + y, the face block is mt = [5/12 1/4; 1/4 7/12].
! A 2-point Gauss rule integrates this block exactly.
! With a constant tau = 3, the face block is 3 m.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix1_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: master, slave, facet
REAL(DFP) :: m(2, 2), mt(2, 2), y(2)

CALL FaceData(master, slave, facet)
m = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
mt = RESHAPE([5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP], [2, 2]) / 12.0_DFP
y = 0.5_DFP * (1.0_DFP + [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP))

! Test 1: tau = 1 + y at the quadrature points
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=1.0_DFP + y, ans=ans, &
    nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "real tau: nrow, ncol")
  CALL OK(ALL(ABS(ans - Expected(mt, mt, mt, mt)) .LT. tol), &
          "real tau: exact matrix")
END BLOCK

! Test 2: constant tau = 3
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=[3.0_DFP, 3.0_DFP], &
    ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans - 3.0_DFP * Expected(m, m, m, m)) .LT. tol), &
          "constant tau: exact matrix")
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
