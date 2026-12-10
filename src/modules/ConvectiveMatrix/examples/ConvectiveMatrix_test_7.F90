!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: DEL_X_ALL without opt stacks the blocks in rows
!
! With DEL_X_ALL, opt selects the layout of the blocks. It is optional,
! and the default opt = 1 puts the block of direction k in the rows
! (k - 1) * nns + 1 to k * nns. The 2D element has 3 shape functions and
! one quadrature point, so each block is an outer product.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X_ALL
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix_
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: cval = 2.5_DFP
REAL(DFP), PARAMETER :: wt = 0.5_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: c
REAL(DFP) :: onTrial(6, 3), onTest(6, 3)
INTEGER(I4B) :: ii, jj, kk

CALL OnePointElement([0.2_DFP, 0.3_DFP, 0.5_DFP], elemsd)
c = NodalVariable(cval, TypeFEVariableScalar, TypeFEVariableConstant)

! Derivative on the trial function (onTrial) and on the test function
DO kk = 1, 2
  DO jj = 1, 3
    DO ii = 1, 3
      onTrial((kk - 1) * 3 + ii, jj) = wt * elemsd%N(ii, 1) &
                                       * elemsd%dNdXt(jj, kk, 1)
      onTest((kk - 1) * 3 + ii, jj) = wt * elemsd%dNdXt(ii, kk, 1) &
                                      * elemsd%N(jj, 1)
    END DO
  END DO
END DO

! Test 1: ConvectiveMatrix without a coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, term1=DEL_NONE, &
                         term2=DEL_X_ALL)
  CALL OK(Matches(ans, onTrial), "ConvectiveMatrix, on trial")

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, term1=DEL_X_ALL, &
                         term2=DEL_NONE)
  CALL OK(Matches(ans, onTest), "ConvectiveMatrix, on test")
END BLOCK

! Test 2: ConvectiveMatrix_ without a coefficient
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL ConvectiveMatrix_(test=elemsd, trial=elemsd, term1=DEL_NONE, &
                         term2=DEL_X_ALL, nrow=nrow, ncol=ncol, ans=ans)
  CALL OK(Matches(ans(1:nrow, 1:ncol), onTrial), &
          "ConvectiveMatrix_, on trial")

  CALL ConvectiveMatrix_(test=elemsd, trial=elemsd, term1=DEL_X_ALL, &
                         term2=DEL_NONE, nrow=nrow, ncol=ncol, ans=ans)
  CALL OK(Matches(ans(1:nrow, 1:ncol), onTest), &
          "ConvectiveMatrix_, on test")
END BLOCK

! Test 3: ConvectiveMatrix with a scalar coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_NONE, &
                         term2=DEL_X_ALL)
  CALL OK(Matches(ans, cval * onTrial), &
          "ConvectiveMatrix with c, on trial")

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_X_ALL, &
                         term2=DEL_NONE)
  CALL OK(Matches(ans, cval * onTest), &
          "ConvectiveMatrix with c, on test")
END BLOCK

! Test 4: ConvectiveMatrix_ with a scalar coefficient
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL ConvectiveMatrix_(test=elemsd, trial=elemsd, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_NONE, &
                         term2=DEL_X_ALL, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(Matches(ans(1:nrow, 1:ncol), cval * onTrial), &
          "ConvectiveMatrix_ with c, on trial")

  CALL ConvectiveMatrix_(test=elemsd, trial=elemsd, c=c, &
                         crank=TypeFEVariableScalar, term1=DEL_X_ALL, &
                         term2=DEL_NONE, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(Matches(ans(1:nrow, 1:ncol), cval * onTest), &
          "ConvectiveMatrix_ with c, on test")
END BLOCK

CONTAINS

! .TRUE. if a and b have the same shape and the same values
FUNCTION Matches(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = MAXVAL(ABS(a - b)) .LT. tol
END FUNCTION Matches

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
