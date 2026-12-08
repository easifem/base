!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Nitsche penalty matrix along a coordinate axis
!
! The shape data is the same as in ElasticNitscheMatrix_test_1. The
! argument dim selects the unit vector e = e_dim. With alpha = 5 only
! the diagonal block (dim, dim) is nonzero:
!
! ans((dim-1)*nns+I, (dim-1)*nns+J) = sum_q w_q alpha N_I N_J.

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
REAL(DFP), PARAMETER :: alpha = 5.0_DFP
TYPE(ElemShapeData_) :: elem
TYPE(FEVariable_) :: alphaVar
REAL(DFP), ALLOCATABLE :: alphaq(:)

CALL MakeElem(elem)
alphaq = [alpha, alpha]
alphaVar = NodalVariable(alpha, Scalar, Constant)

! Test 1: constant alpha, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, &
                               dim=idim)
    CALL CheckAns(ans, RefDim(idim), "alpha, dim="//cdim)
  END DO
END BLOCK

! Test 2: alpha at quadrature points, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alphaq, &
                               dim=idim)
    CALL CheckAns(ans, RefDim(idim), "alpha(:), dim="//cdim)
  END DO
END BLOCK

! Test 3: alpha as FEVariable, dim = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: idim
  CHARACTER(1) :: cdim

  DO idim = 1, 2
    WRITE (cdim, "(I1)") idim
    ans = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alphaVar, &
                               dim=idim)
    CALL CheckAns(ans, RefDim(idim), "FEVariable alpha, dim="//cdim)
  END DO
END BLOCK

! Test 4: dim = 1 plus dim = 2 equals evec overloads summed over axes
BLOCK
  REAL(DFP), ALLOCATABLE :: a1(:, :), a2(:, :), a3(:, :), a4(:, :)
  a1 = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, dim=1)
  a2 = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, dim=2)
  a3 = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, &
                            evec=[1.0_DFP, 0.0_DFP])
  a4 = ElasticNitscheMatrix(test=elem, trial=elem, alpha=alpha, &
                            evec=[0.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(a1 + a2 - a3 - a4) .LT. tol), "dim matches evec = e_dim")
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

!> Reference: block (idim, idim) is sum_q w_q alpha N_I N_J
FUNCTION RefDim(idim) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: idim
  !! 1 or 2
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: wq
  INTEGER(I4B) :: nns, ips, ii, jj, r0

  nns = elem%nns
  ALLOCATE (ans(nns * 2, nns * 2))
  ans = 0.0_DFP
  r0 = (idim - 1) * nns
  DO ips = 1, elem%nips
    wq = elem%ws(ips) * elem%js(ips) * elem%thickness(ips) * alpha
    DO jj = 1, nns
      DO ii = 1, nns
        ans(r0 + ii, r0 + jj) = ans(r0 + ii, r0 + jj) &
                                + wq * elem%N(ii, ips) * elem%N(jj, ips)
      END DO
    END DO
  END DO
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

END PROGRAM main
