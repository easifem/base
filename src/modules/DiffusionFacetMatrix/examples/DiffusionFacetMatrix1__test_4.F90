!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: DiffusionFacetMatrix1_ with JumpFEWorkData_
!
! The face data is the same as in DiffusionFacetMatrix2__test_1.
! The face is x = 1, with y from 0 to 1.
! The penalty is tau = 1 + y at the face points.
! The face functions are 1 - y and y. Their weighted mass matrix is
! Mt = [5 3; 3 7]/12. The master blocks and the slave blocks hold Mt.
! The two off-diagonal blocks hold -Mt.
!
! - Test 1: exact matrix. The facet data of the slave is not allocated,
!   because the method does not use it.
! - Test 2: the same matrix as with the shape data of the cells.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: JumpFEWorkData_
USE DiffusionFacetMatrix_Method, ONLY: DiffusionFacetMatrix1_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: mf(2) = [2, 3], sf(2) = [5, 8]
TYPE(ElemShapeData_) :: master, slave, facet
TYPE(JumpFEWorkData_) :: obj
REAL(DFP) :: tau(2), ans(8, 8)
INTEGER(I4B) :: nrow, ncol

CALL FaceData(master, slave, facet)
obj%master%elemsd = master
obj%slave%elemsd = slave
obj%master%facetElemsd = facet

! On the face, y is the shape function of the master node (1,1)
tau = 1.0_DFP + master%N(3, :)

CALL DiffusionFacetMatrix1_(obj=obj, tau=tau, ans=ans, nrow=nrow, ncol=ncol)

! Test 1: exact matrix
BLOCK
  REAL(DFP) :: mt(2, 2), ref(8, 8)

  mt = RESHAPE([5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP], [2, 2]) / 12.0_DFP
  ref = 0.0_DFP
  ref(mf, mf) = mt
  ref(mf, sf) = -mt
  ref(sf, mf) = -mt
  ref(sf, sf) = mt

  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "JumpFEWorkData_: nrow, ncol")
  CALL OK(ALL(ABS(ans - ref) .LT. tol), "JumpFEWorkData_: exact matrix")
END BLOCK

! Test 2: the shape data given one by one
BLOCK
  REAL(DFP) :: ans1(8, 8)

  CALL DiffusionFacetMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=tau, ans=ans1, nrow=nrow, &
    ncol=ncol)
  CALL OK(ALL(ABS(ans - ans1) .LT. tol), &
          "JumpFEWorkData_: same as the shape data method")
END BLOCK

CONTAINS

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
