!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Nitsche matrix of the traction along a coordinate axis
!
! The shape data is the same as in ElasticNitscheMatrix_test_1. The
! argument dim selects the unit vector e = e_dim. The result must be the
! same as the evec overloads with evec = e_dim:
!
! ans((dim-1)*nns+I, (k-1)*nns+J) = sum_q w_q N_I (sigma(N_J e_k) n)_dim,
!
! and all other rows are zero.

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
TYPE(ElemShapeData_) :: elem
TYPE(FEVariable_) :: lamVar, muVar
REAL(DFP), ALLOCATABLE :: lamq(:), muq(:)

CALL MakeElem(elem)
lamq = [lam, lam]
muq = [mu, mu]
lamVar = NodalVariable(lam, Scalar, Constant)
muVar = NodalVariable(mu, Scalar, Constant)

! Test 1: lambda and mu at quadrature points, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, lambda=lamq, &
                               mu=muq, dim=idim)
    CALL CheckAns(ans, RefDim(idim), "lambda(:), mu(:), dim="//cdim)
  END DO
END BLOCK

! Test 2: constant lambda and mu, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, lambda=lam, &
                               mu=mu, dim=idim)
    CALL CheckAns(ans, RefDim(idim), "lambda, mu, dim="//cdim)
  END DO
END BLOCK

! Test 3: lambda and mu as FEVariable, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, lambda=lamVar, &
                               mu=muVar, dim=idim)
    CALL CheckAns(ans, RefDim(idim), "FEVariable, dim="//cdim)
  END DO
END BLOCK

CONTAINS

!> Checks the shape and the values of ans against ref
SUBROUTINE CheckAns(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! result of ElasticNitscheMatrix
  REAL(DFP), INTENT(IN) :: ref(:, :)
  !! expected result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (isok) CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

!> Reference for the unit direction e_dim
FUNCTION RefDim(idim) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: idim
  !! 1 or 2
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: ev(2, 2)

  ev = 0.0_DFP
  ev(idim, :) = 1.0_DFP
  ans = RefA(elem, ev)
END FUNCTION RefDim

!> Shape data on a boundary: nsd = 2, nns = 3, nips = 2.
! The weights give w_q = ws * js * thickness = [1, 0.5].
SUBROUTINE MakeElem(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data, set by hand

  obj%nsd = 2
  obj%xidim = 1
  obj%nns = 3
  obj%nips = 2
  obj%N = RESHAPE([0.5_DFP, 0.3_DFP, 0.2_DFP, &
                   0.1_DFP, 0.6_DFP, 0.3_DFP], [3, 2])
  ALLOCATE (obj%dNdXt(3, 2, 2))
  obj%dNdXt(:, :, 1) = RESHAPE([-1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                -1.0_DFP, 0.0_DFP, 1.0_DFP], [3, 2])
  obj%dNdXt(:, :, 2) = 2.0_DFP * obj%dNdXt(:, :, 1)
  obj%ws = [0.5_DFP, 0.25_DFP]
  obj%js = [2.0_DFP, 2.0_DFP]
  obj%thickness = [1.0_DFP, 1.0_DFP]
  obj%normal = RESHAPE([0.6_DFP, 0.8_DFP, 0.0_DFP, &
                        -0.8_DFP, 0.6_DFP, 0.0_DFP], [3, 2])
END SUBROUTINE MakeElem

!> Reference matrix sum_q w_q e_i N_I (e . sigma(N_J e_k) n)
FUNCTION RefA(obj, ev) RESULT(ans)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  !! shape data
  REAL(DFP), INTENT(IN) :: ev(:, :)
  !! direction at each quadrature point, (nsd, nips)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: wq, n(2), t(2), gn(2), s
  INTEGER(I4B) :: nns, nsd, ips, ii, jj, i, k

  nns = obj%nns
  nsd = obj%nsd
  ALLOCATE (ans(nns * nsd, nns * nsd))
  ans = 0.0_DFP
  DO ips = 1, obj%nips
    wq = obj%ws(ips) * obj%js(ips) * obj%thickness(ips)
    n = obj%normal(1:2, ips)
    DO k = 1, nsd
      DO jj = 1, nns
        gn = obj%dNdXt(jj, 1:2, ips)
        ! t = sigma(N_J e_k) n
        t = lam * gn(k) * n + mu * n(k) * gn
        t(k) = t(k) + mu * DOT_PRODUCT(gn, n)
        s = DOT_PRODUCT(ev(:, ips), t)
        DO i = 1, nsd
          DO ii = 1, nns
            ans((i - 1) * nns + ii, (k - 1) * nns + jj) = &
              ans((i - 1) * nns + ii, (k - 1) * nns + jj) &
              + wq * ev(i, ips) * obj%N(ii, ips) * s
          END DO
        END DO
      END DO
    END DO
  END DO
END FUNCTION RefA

END PROGRAM main
