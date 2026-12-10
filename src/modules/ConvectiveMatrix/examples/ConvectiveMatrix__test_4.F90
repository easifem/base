!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: ConvectiveMatrix_ with c and DEL_X_ALL on trial, column blocks
!
! With term1 = DEL_NONE, term2 = DEL_X_ALL and opt = 2, the block of
! direction k is int c N_I dN_J/dx_k dx. It sits in the columns
! (k - 1) * nns + 1 to k * nns. The 2D test and trial data have 2 and 3
! shape functions and one quadrature point.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X_ALL
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix_
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: cval = 2.5_DFP
REAL(DFP), PARAMETER :: wt = 0.5_DFP
REAL(DFP), PARAMETER :: sentinel = 99.0_DFP
TYPE(ElemShapeData_) :: test, trial
TYPE(FEVariable_) :: c
REAL(DFP) :: ans(4, 8), expected(2, 6)
INTEGER(I4B) :: nrow, ncol, jj, kk

CALL OnePointElement([0.3_DFP, 0.7_DFP], test)
CALL OnePointElement([0.2_DFP, 0.3_DFP, 0.5_DFP], trial)
c = NodalVariable(cval, TypeFEVariableScalar, TypeFEVariableConstant)

DO kk = 1, 2
  DO jj = 1, 3
    expected(:, (kk - 1) * 3 + jj) = cval * wt * test%N(:, 1) &
                                     * trial%dNdXt(jj, kk, 1)
  END DO
END DO

ans = sentinel
CALL ConvectiveMatrix_(test=test, trial=trial, c=c, &
                       crank=TypeFEVariableScalar, term1=DEL_NONE, &
                       term2=DEL_X_ALL, opt=2, ans=ans, nrow=nrow, &
                       ncol=ncol)

! Test 1: the size is nns(test) by nsd * nns(trial)
CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 6, "opt=2: nrow, ncol")

! Test 2: the blocks of the two directions are side by side
CALL OK(MAXVAL(ABS(ans(1:2, 1:6) - expected)) .LT. tol, "opt=2: values")

! Test 3: the rest of ans does not change
CALL OK(ALL(ans(3:, :) .EQ. sentinel) .AND. &
        ALL(ans(:, 7:) .EQ. sentinel), "opt=2: rest of ans untouched")

CONTAINS

! 2D element data with one quadrature point of weight wt.
! dN_I/dx_k = I + 10 k
SUBROUTINE OnePointElement(N, obj)
  REAL(DFP), INTENT(IN) :: N(:)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  INTEGER(I4B) :: ia, idim

  obj%nsd = 2
  obj%xidim = 2
  obj%nns = SIZE(N)
  obj%nips = 1
  ALLOCATE (obj%N(obj%nns, 1), obj%dNdXt(obj%nns, 2, 1), &
            obj%ws(1), obj%js(1), obj%thickness(1))
  obj%thickness = 1.0_DFP
  obj%ws = wt
  obj%js = 1.0_DFP
  obj%N(:, 1) = N
  DO idim = 1, 2
    DO ia = 1, obj%nns
      obj%dNdXt(ia, idim, 1) = REAL(ia + 10 * idim, DFP)
    END DO
  END DO
END SUBROUTINE OnePointElement

END PROGRAM main
