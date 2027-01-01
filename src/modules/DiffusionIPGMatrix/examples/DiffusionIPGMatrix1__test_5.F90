!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Add the scaled jump-jump matrix to an existing matrix
!
! The face is x = 1, with y from 0 to 1. The master is the unit square and
! the slave is the square next to it. The face functions are 1 - y and y.
! Their mass matrix is m = [2 1; 1 2]/6. With the weight 1 + y it is
! mt = [5 3; 3 7]/12.
!
! - no tau: every block holds m, the off-diagonal blocks hold -m
! - tau = 1 + y: the same with mt
! - tau = 2 on the master and 1 + y on the slave: the columns of the
!   master hold 2 m, the columns of the slave hold mt
!
! The calls with the shape data use only the first 3 test functions of the
! master, so the matrix is 7 x 8. The call with JumpFEWorkData_ uses all
! functions, so the matrix is 8 x 8. The old values of ans are all
! different. Each test also checks that the values outside nrow and ncol
! do not change.
!
! - Test 1: addContribution is true, ans = 0.5 * ans - 3 * M.
! - Test 2: addContribution is true, ansCoeff = 1, scale = 1,
!   ans = ans + M.
! - Test 3: addContribution is false, ans = -3 * M. The value of ansCoeff
!   has no effect.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: JumpFEWorkData_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: math => TypeMathOpt
USE DiffusionIPGMatrix_Method, ONLY: DiffusionIPGMatrix1_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: allRows(8) = [1, 2, 3, 4, 5, 6, 7, 8]
INTEGER(I4B), PARAMETER :: testRows(7) = [1, 2, 3, 5, 6, 7, 8]
TYPE(ElemShapeData_) :: master, slave, facet, test
TYPE(JumpFEWorkData_) :: obj
REAL(DFP) :: m(2, 2), mt(2, 2)
TYPE(FEVariable_) :: masterScalar, slaveScalar
REAL(DFP) :: tau(2), ans(10, 10), old(10, 10)
INTEGER(I4B) :: nrow, ncol, ii, jj

CALL FaceData(master, slave, facet)
obj%master%elemsd = master
obj%slave%elemsd = slave
obj%master%facetElemsd = facet

! the first 3 test functions of the master
test = master
test%nns = 3

! On the face, y is the shape function of the master node (1,1)
tau = 1.0_DFP + master%N(3, :)

! The slave nodes are (1,0), (2,0), (2,1), (1,1), so tau = 1 + y
masterScalar = QuadratureVariable(2.0_DFP, Scalar, Constant)
slaveScalar = NodalVariable([1.0_DFP, 1.0_DFP, 2.0_DFP, 2.0_DFP], Scalar, &
                        Space)

m = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
mt = RESHAPE([5.0_DFP, 3.0_DFP, 3.0_DFP, 7.0_DFP], [2, 2]) / 12.0_DFP

DO jj = 1, 10
  DO ii = 1, 10
    old(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

! Test 1: scale the old values and add the scaled matrix
CALL Check(0.5_DFP, -3.0_DFP, math%yes, 0.5_DFP, "0.5 * ans - 3 * M")

! Test 2: add the matrix to the old values
CALL Check(1.0_DFP, 1.0_DFP, math%yes, 1.0_DFP, "ans + M")

! Test 3: overwrite the old values
CALL Check(0.5_DFP, -3.0_DFP, math%no, 0.0_DFP, "overwrite, -3 * M")

CONTAINS

SUBROUTINE Check(ansCoeff, scale, addContribution, oldCoeff, label)
  REAL(DFP), INTENT(IN) :: ansCoeff, scale
  !! coefficients given to the method
  LOGICAL(LGT), INTENT(IN) :: addContribution
  !! given to the method
  REAL(DFP), INTENT(IN) :: oldCoeff
  !! expected coefficient of the old values
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks

  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=test, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(IsExact(Expected(m, m), testRows, oldCoeff, scale), &
          label//": no tau")

  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=test, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, tau=tau, ansCoeff=ansCoeff, &
    scale=scale, addContribution=addContribution, ans=ans, nrow=nrow, &
    ncol=ncol)
  CALL OK(IsExact(Expected(mt, mt), testRows, oldCoeff, scale), &
          label//": tau = 1 + y")

  ans = old
  CALL DiffusionIPGMatrix1_( &
    masterTest=test, slaveTest=slave, masterTrial=master, &
    slaveTrial=slave, facetElemsd=facet, masterTau=masterScalar, &
    masterTauRank=Scalar, slaveTau=slaveScalar, slaveTauRank=Scalar, &
    ansCoeff=ansCoeff, scale=scale, addContribution=addContribution, &
    ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(IsExact(Expected(2.0_DFP * m, mt), testRows, oldCoeff, scale), &
          label//": two tau")

  ans = old
  CALL DiffusionIPGMatrix1_( &
    obj=obj, tau=tau, ansCoeff=ansCoeff, scale=scale, &
    addContribution=addContribution, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(IsExact(Expected(mt, mt), allRows, oldCoeff, scale), &
          label//": JumpFEWorkData_")
END SUBROUTINE Check

FUNCTION IsExact(ref, rows, oldCoeff, scale) RESULT(isok)
  REAL(DFP), INTENT(IN) :: ref(8, 8)
  !! exact facet matrix with all test functions
  INTEGER(I4B), INTENT(IN) :: rows(:)
  !! rows of ref which the method returns
  REAL(DFP), INTENT(IN) :: oldCoeff, scale
  !! expected coefficients of the old values and of the facet matrix
  LOGICAL(LGT) :: isok
  !! true if nrow, ncol and the block are exact and the rest of ans is
  !! unchanged

  INTEGER(I4B) :: n

  n = SIZE(rows)
  isok = nrow .EQ. n .AND. ncol .EQ. 8
  isok = isok .AND. ALL(ABS(ans(1:n, 1:8) - oldCoeff * old(1:n, 1:8) &
                            - scale * ref(rows, :)) .LE. tol)
  isok = isok .AND. ALL(ans(n + 1:, :) .EQ. old(n + 1:, :)) .AND. &
         ALL(ans(:, 9:) .EQ. old(:, 9:))
END FUNCTION IsExact

! Places the 2 by 2 face blocks into the 8 by 8 matrix.
! The columns of the master hold mm, the columns of the slave hold ms.
! The off-diagonal blocks get a minus sign.
FUNCTION Expected(mm, ms) RESULT(ref)
  REAL(DFP), INTENT(IN) :: mm(2, 2), ms(2, 2)
  REAL(DFP) :: ref(8, 8)
  INTEGER(I4B), PARAMETER :: mf(2) = [2, 3], sf(2) = [5, 8]

  ref = 0.0_DFP
  ref(mf, mf) = mm
  ref(mf, sf) = -ms
  ref(sf, mf) = -mm
  ref(sf, sf) = ms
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
