!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: ConvectiveMatrix_ with c and DEL_X_ALL on the test function
!
! With term1 = DEL_X_ALL and term2 = DEL_NONE, the block of direction k is
! int c dN_I/dx_k N_J dx. The rows I belong to test and the columns J to
! trial. The 2D test and trial data have 2 and 3 shape functions and one
! quadrature point, so a swap of test and trial gives a wrong matrix.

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
TYPE(ElemShapeData_) :: test, trial
TYPE(FEVariable_) :: c
REAL(DFP) :: rowBlocks(4, 3), colBlocks(2, 6)
INTEGER(I4B) :: ii, jj, kk

CALL OnePointElement([0.3_DFP, 0.7_DFP], 1.0_DFP, test)
CALL OnePointElement([0.2_DFP, 0.3_DFP, 0.5_DFP], -2.0_DFP, trial)
c = NodalVariable(cval, TypeFEVariableScalar, TypeFEVariableConstant)

DO kk = 1, 2
  DO jj = 1, 3
    DO ii = 1, 2
      rowBlocks((kk - 1) * 2 + ii, jj) = cval * wt &
                                  * test%dNdXt(ii, kk, 1) * trial%N(jj, 1)
      colBlocks(ii, (kk - 1) * 3 + jj) = cval * wt &
                                  * test%dNdXt(ii, kk, 1) * trial%N(jj, 1)
    END DO
  END DO
END DO

! Test 1: opt = 1 stacks the blocks in rows
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL ConvectiveMatrix_(test=test, trial=trial, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_X_ALL, &
                         term2=DEL_NONE, opt=1, ans=ans, nrow=nrow, &
                         ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 3, "opt=1: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:3) - rowBlocks)) .LT. tol, &
          "opt=1: values")
END BLOCK

! Test 2: opt = 2 stacks the blocks in columns
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL ConvectiveMatrix_(test=test, trial=trial, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_X_ALL, &
                         term2=DEL_NONE, opt=2, ans=ans, nrow=nrow, &
                         ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 6, "opt=2: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:6) - colBlocks)) .LT. tol, &
          "opt=2: values")
END BLOCK

CONTAINS

! 2D element data with one quadrature point of weight wt.
! dN_I/dx_k = factor (I + 10 k)
SUBROUTINE OnePointElement(N, factor, obj)
  REAL(DFP), INTENT(IN) :: N(:)
  REAL(DFP), INTENT(IN) :: factor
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
      obj%dNdXt(ia, idim, 1) = factor * REAL(ia + 10 * idim, DFP)
    END DO
  END DO
END SUBROUTINE OnePointElement

END PROGRAM main
