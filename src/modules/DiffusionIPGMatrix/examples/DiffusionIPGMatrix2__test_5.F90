!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: DiffusionIPGMatrix2_ scales the matrix and adds it to ans
!
! The face data is the same as in DiffusionIPGMatrix2__test_1.
! The face is x = 1, with y from 0 to 1, and normal (1, 0).
! G is the block of d/dx and Gt is the block of (1 + y) d/dx.
! Hm is the block of d/dy for the master trial functions.
!
! M is the exact jump-average matrix. The old value of ans(i, j) is i + 10 j.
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
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionIPGMatrix_Method, ONLY: DiffusionIPGMatrix2_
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
TYPE(FEVariable_) :: varMaster, varSlave, matMaster, matSlave
REAL(DFP) :: ans(9, 9), old(9, 9), tau(2), g(2, 4), gt(2, 4), hm(2, 4)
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

g = RESHAPE([-2.0_DFP, -1.0_DFP, 2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP, &
             -1.0_DFP, -2.0_DFP], [2, 4]) / 6.0_DFP
gt = RESHAPE([-5.0_DFP, -3.0_DFP, 5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP, &
              -3.0_DFP, -7.0_DFP], [2, 4]) / 12.0_DFP
hm = RESHAPE([0.0_DFP, 0.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, &
              0.0_DFP, 0.0_DFP], [2, 4]) / 2.0_DFP

! On the face, y is the shape function of the master node (1,1)
tau = 1.0_DFP + master%N(3, :)

! The slave nodes are (1,0), (2,0), (2,1), (1,1), so varSlave = 1 + y
varMaster = QuadratureVariable(2.0_DFP, Scalar, Constant)
varSlave = NodalVariable([1.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP], Scalar, &
                         Space)

! The flux is n_i tau_ij d/dx_j. With n = (1, 0), it uses the first row
matMaster = QuadratureVariable( &
            RESHAPE([2.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP], [2, 2]), &
            Matrix, Constant)
matSlave = QuadratureVariable( &
           RESHAPE([3.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2]), &
           Matrix, Constant)

! Test 1: no tau
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(g, g), "no tau")
END DO

! Test 2: tau = 1 + y at the face points
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=tau, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(gt, gt), "tau at the points")
END DO

! Test 3: scalar FE variables, tau = 2 on the master and 1 + y on the slave
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    masterTau=varMaster, masterTauRank=Scalar, &
    slaveTau=varSlave, slaveTauRank=Scalar, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(2.0_DFP * g, gt), "scalar FEVariable_")
END DO

! Test 4: matrix FE variables, [2 1; 0 3] on the master and
! [3 0; 1 1] on the slave
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    masterTau=matMaster, masterTauRank=Matrix, &
    slaveTau=matSlave, slaveTauRank=Matrix, &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(2.0_DFP * g + hm, 3.0_DFP * g), "matrix FEVariable_")
END DO

! Test 5: tau = 1 + y on the master and 2 on the slave, at the face points
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    masterTau=tau, slaveTau=[2.0_DFP, 2.0_DFP], &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(gt, 2.0_DFP * g), "tau of each side")
END DO

! Test 6: the tau of test 5, face data in JumpFEWorkData_
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    obj=obj, masterTau=tau, slaveTau=[2.0_DFP, 2.0_DFP], &
    ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(gt, 2.0_DFP * g), "JumpFEWorkData_")
END DO

! Test 7: constant tau, 2 on the master and 3 on the slave
DO ii = 1, 2
  add = ii .EQ. 1
  ans = old
  CALL DiffusionIPGMatrix2_( &
    masterTest=master, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, &
    masterTau=2.0_DFP, slaveTau=3.0_DFP, ansCoeff=3.0_DFP, scale=-0.5_DFP, &
    addContribution=add, ans=ans, nrow=nrow, ncol=ncol)
  CALL Check(ExpectedA(2.0_DFP * g, 3.0_DFP * g), "constant tau")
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
