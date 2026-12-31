!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: DiffusionIPGMatrix1_ scales the matrix and adds it to ans
!
! The face data is the same as in DiffusionIPGMatrix1__test_1.
! The face is x = 1, with y from 0 to 1, and normal (1, 0).
! The face functions are 1 - y and y. Their mass matrix is m = [2 1; 1 2]/6.
! With the weight 1 + y it is mt = [5 3; 3 7]/12.
!
! M is the exact jump-jump matrix. The old value of ans(i, j) is i + 10 j.
! Each test calls one overload two times, with ansCoeff = 3 and
! scale = -0.5.
!
! - addContribution is true: ans = 3 ans - 0.5 M.
! - addContribution is false: ans = -0.5 M.
!
! The tests also check that the values outside nrow and ncol do not change.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: JumpFEWorkData_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionIPGMatrix_Method, ONLY: DiffusionIPGMatrix1_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ElemShapeData_) :: master, slave, facet
TYPE(JumpFEWorkData_) :: obj
TYPE(FEVariable_) :: varMaster, varSlave
REAL(DFP) :: ans(9, 9), old(9, 9), tau(2), m(2, 2), mt(2, 2)
INTEGER(I4B) :: nrow, ncol, ii, jj
LOGICAL(LGT) :: add

CALL FaceData(master, slave, facet)
obj%master%elemsd = master
obj%slave%elemsd = slave
obj%master%facetElemsd = facet

DO jj = 1, 9
  DO ii = 1, 9
    old(ii, jj) = REAL(ii + 10 * jj, kind=DFP)
  END DO
END DO

m = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
mt = RESHAPE([5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP], [2, 2]) / 12.0_DFP

! On the face, y is the shape function of the master node (1,1)
tau = 1.0_DFP + master%N(3, :)

! The slave nodes are (1,0), (2,0), (2,1), (1,1), so varSlave = 1 + y
varMaster = QuadratureVariable(2.0_DFP, Scalar, Constant)
varSlave = NodalVariable([1.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP], Scalar, &
                         Space)

! Test 1: no tau
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(Expected(m, m, m, m), "no tau")
END DO

! Test 2: tau = 1 + y at the face points
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=tau, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(Expected(mt, mt, mt, mt), "tau at the points")
END DO

! Test 3: FE variables, tau = 2 on the master and nodal 1 + y on the slave
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    masterTau=varMaster, masterTauRank=Scalar, &
    slaveTau=varSlave, slaveTauRank=Scalar, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(Expected(2.0_DFP * m, mt, 2.0_DFP * m, mt), "FEVariable_")
END DO

! Test 4: face data in JumpFEWorkData_
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix1_( &
    obj=obj, tau=tau, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(Expected(mt, mt, mt, mt), "JumpFEWorkData_")
END DO

CONTAINS

! Checks the size, the values and the entries outside nrow and ncol
SUBROUTINE Check(ref, label)
  REAL(DFP), INTENT(IN) :: ref(8, 8)
  !! exact facet matrix
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check

  REAL(DFP) :: c
  LOGICAL(LGT) :: isok

  c = MERGE(3.0_DFP, 0.0_DFP, add)
  isok = nrow .EQ. 8 .AND. ncol .EQ. 8 .AND. &
         ALL(ABS(ans(1:8, 1:8) - c * old(1:8, 1:8) + 0.5_DFP * ref) &
             .LT. tol) .AND. &
         ALL(ans(9, :) .EQ. old(9, :)) .AND. ALL(ans(:, 9) .EQ. old(:, 9))
  CALL OK(isok, label//MERGE(": add", ": set", add))
END SUBROUTINE Check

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
