!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Nitsche penalty matrix along a direction evec
!
! The shape data is the same as in ElasticNitscheMatrix_test_1. With
! alpha = 5 and a constant direction e, every overload that takes alpha
! and evec must give
!
! ans((i-1)*nns+I, (j-1)*nns+J) = sum_q w_q alpha e_i e_j N_I N_J.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE ElasticNitscheMatrix_Method, ONLY: ElasticNitscheMatrix
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: alpha = 5.0_DFP
REAL(DFP), PARAMETER :: e(2) = [0.3_DFP, -0.7_DFP]
TYPE(ElemShapeData_) :: elem
TYPE(FEVariable_) :: alphaVar, evecVar
REAL(DFP), ALLOCATABLE :: ref(:, :), eq(:, :), alphaq(:)

CALL MakeElem(elem)
eq = SPREAD(e, 2, 2)
alphaq = [alpha, alpha]
ref = RefPenalty(elem, eq)
alphaVar = NodalVariable(alpha, Scalar, Constant)
evecVar = NodalVariable(e, Vector, Constant)

! Test 1: alpha and evec at quadrature points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alphaq, evec=eq)
  CALL CheckAns(ans, "alpha(:), evec(:,:)")
END BLOCK

! Test 2: constant alpha, evec at quadrature points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, evec=eq)
  CALL CheckAns(ans, "alpha, evec(:,:)")
END BLOCK

! Test 3: constant alpha and evec
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, evec=e)
  CALL CheckAns(ans, "alpha, evec(:)")
END BLOCK

! Test 4: constant alpha, evec as FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, &
                             evec=evecVar)
  CALL CheckAns(ans, "alpha, FEVariable evec")
END BLOCK

! Test 5: alpha and evec as FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alphaVar, &
                             evec=evecVar)
  CALL CheckAns(ans, "FEVariable alpha, evec")
END BLOCK

! Test 6: the matrix is symmetric when test and trial are the same
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, evec=e)
  CALL OK(ALL(ABS(ans - TRANSPOSE(ans)) .LT. tol), "symmetric")
END BLOCK

CONTAINS

!> Checks the shape and the values of ans against ref
SUBROUTINE CheckAns(ans, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! result of ElasticNitscheMatrix
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (isok) CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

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

!> Reference matrix sum_q w_q alpha e_i e_j N_I N_J
FUNCTION RefPenalty(obj, ev) RESULT(ans)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  !! shape data
  REAL(DFP), INTENT(IN) :: ev(:, :)
  !! direction at each quadrature point, (nsd, nips)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: wq
  INTEGER(I4B) :: nns, nsd, ips, ii, jj, i, j

  nns = obj%nns
  nsd = obj%nsd
  ALLOCATE (ans(nns * nsd, nns * nsd))
  ans = 0.0_DFP
  DO ips = 1, obj%nips
    wq = obj%ws(ips) * obj%js(ips) * obj%thickness(ips) * alpha
    DO j = 1, nsd
      DO jj = 1, nns
        DO i = 1, nsd
          DO ii = 1, nns
            ans((i - 1) * nns + ii, (j - 1) * nns + jj) = &
              ans((i - 1) * nns + ii, (j - 1) * nns + jj) &
              + wq * ev(i, ips) * ev(j, ips) &
              * obj%N(ii, ips) * obj%N(jj, ips)
          END DO
        END DO
      END DO
    END DO
  END DO
END FUNCTION RefPenalty

END PROGRAM main
