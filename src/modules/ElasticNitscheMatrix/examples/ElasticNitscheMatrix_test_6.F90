!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Nitsche matrix of the traction along a coordinate axis in 3D
!
! The test function has 2 shape functions and the trial function has 3.
! The argument dim selects the unit vector e = e_dim. The result must be
! the same as the evec overloads with evec = e_dim. Only the rows
! (dim-1)*nns1+1 : dim*nns1 can be nonzero.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE ElasticNitscheMatrix_Method, ONLY: ElasticNitscheMatrix
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: lam = 2.0_DFP, mu = 3.0_DFP
INTEGER(I4B), PARAMETER :: nsd = 3, nns1 = 2, nns2 = 3, nips = 2
TYPE(ElemShapeData_) :: test, trial
TYPE(FEVariable_) :: lamVar, muVar
REAL(DFP) :: lamq(nips), muq(nips), evec(nsd)
REAL(DFP), ALLOCATABLE :: ans(:, :), ref(:, :)
INTEGER(I4B) :: idim
CHARACTER(1) :: cdim

CALL MakeTest(test)
CALL MakeTrial(trial)
lamq = [2.0_DFP, 5.0_DFP]
muq = [3.0_DFP, 0.5_DFP]
lamVar = NodalVariable(lam, Scalar, Constant)
muVar = NodalVariable(mu, Scalar, Constant)

DO idim = 1, nsd
  WRITE (cdim, "(I1)") idim
  evec = 0.0_DFP
  evec(idim) = 1.0_DFP

  ! Test 1: lambda and mu at quadrature points
  ref = ElasticNitscheMatrix(test=test, trial=trial, lambda=lamq, &
                             mu=muq, evec=evec)
  ans = ElasticNitscheMatrix(test=test, trial=trial, lambda=lamq, &
                             mu=muq, dim=idim)
  CALL CheckAns("lambda(:), mu(:), dim="//cdim)

  ! Test 2: constant lambda and mu
  ref = ElasticNitscheMatrix(test=test, trial=trial, lambda=lam, &
                             mu=mu, evec=evec)
  ans = ElasticNitscheMatrix(test=test, trial=trial, lambda=lam, &
                             mu=mu, dim=idim)
  CALL CheckAns("lambda, mu, dim="//cdim)

  ! Test 3: lambda and mu as FEVariable
  ans = ElasticNitscheMatrix(test=test, trial=trial, lambda=lamVar, &
                             mu=muVar, dim=idim)
  CALL CheckAns("FEVariable, dim="//cdim)
END DO

CONTAINS

!> Checks ans against ref, and that only the rows of idim are nonzero
SUBROUTINE CheckAns(label)
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL :: isok, inblock
  INTEGER(I4B) :: ii

  isok = ALL(SHAPE(ans) .EQ. [nsd * nns1, nsd * nns2])
  CALL OK(isok, label//": shape")
  IF (.NOT. isok) RETURN

  CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")

  isok = .TRUE.
  DO ii = 1, nsd * nns1
    inblock = (ii - 1) / nns1 + 1 .EQ. idim
    isok = isok .AND. (ANY(ABS(ans(ii, :)) .GT. tol) .EQV. inblock)
  END DO
  CALL OK(isok, label//": nonzero rows")
END SUBROUTINE CheckAns

!> Shape data of the test function, only N is needed
SUBROUTINE MakeTest(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data, set by hand

  obj%nsd = nsd
  obj%xidim = 2
  obj%nns = nns1
  obj%nips = nips
  obj%N = RESHAPE([0.7_DFP, 0.3_DFP, 0.4_DFP, 0.6_DFP], [nns1, nips])
END SUBROUTINE MakeTest

!> Shape data of the trial function on a face in 3D
SUBROUTINE MakeTrial(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data, set by hand

  obj%nsd = nsd
  obj%xidim = 2
  obj%nns = nns2
  obj%nips = nips
  obj%N = RESHAPE([0.5_DFP, 0.3_DFP, 0.2_DFP, &
                   0.1_DFP, 0.6_DFP, 0.3_DFP], [nns2, nips])
  ALLOCATE (obj%dNdXt(nns2, nsd, nips))
  obj%dNdXt(:, :, 1) = RESHAPE([-1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                -1.0_DFP, 0.0_DFP, 1.0_DFP, &
                                0.5_DFP, -0.75_DFP, 0.25_DFP], &
                               [nns2, nsd])
  obj%dNdXt(:, :, 2) = 2.0_DFP * obj%dNdXt(:, :, 1)
  obj%ws = [0.5_DFP, 0.25_DFP]
  obj%js = [2.0_DFP, 2.0_DFP]
  obj%thickness = [1.0_DFP, 1.0_DFP]
  obj%normal = RESHAPE([0.36_DFP, 0.48_DFP, 0.8_DFP, &
                        -0.8_DFP, 0.6_DFP, 0.0_DFP], [3, nips])
END SUBROUTINE MakeTrial

END PROGRAM main
