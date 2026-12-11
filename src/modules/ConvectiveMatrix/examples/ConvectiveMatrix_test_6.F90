!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: The derivative direction on the test function is respected
!
! M(I, J) = int c dN_I/dx_k N_J dx with term1 = DEL_X, DEL_Y or DEL_Z and
! term2 = DEL_NONE. The 3D element has one quadrature point, so M is the
! outer product of dN/dx_k (2 test functions) and N (3 trial functions)
! times the weight. The three directions have different derivatives, so a
! wrong direction gives a wrong matrix.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: DEL_Y
USE BaseType, ONLY: DEL_Z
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
INTEGER(I4B), PARAMETER :: dirs(3) = [DEL_X, DEL_Y, DEL_Z]
CHARACTER(*), PARAMETER :: names(3) = ["DEL_X", "DEL_Y", "DEL_Z"]
TYPE(ElemShapeData_) :: test, trial
TYPE(FEVariable_) :: c
REAL(DFP) :: expected(2, 3)
INTEGER(I4B) :: idir, jj

CALL OnePointElement([0.3_DFP, 0.7_DFP], test)
CALL OnePointElement([0.2_DFP, 0.3_DFP, 0.5_DFP], trial)
c = NodalVariable(cval, TypeFEVariableScalar, TypeFEVariableConstant)

DO idir = 1, 3
  DO jj = 1, 3
    expected(:, jj) = wt * test%dNdXt(:, idir, 1) * trial%N(jj, 1)
  END DO

  ! Test 1: ConvectiveMatrix without a coefficient
  BLOCK
    REAL(DFP), ALLOCATABLE :: ans(:, :)

    ans = ConvectiveMatrix(test=test, trial=trial, term1=dirs(idir), &
                           term2=DEL_NONE)
    CALL OK(Matches(ans, expected), &
            "ConvectiveMatrix, "//names(idir))
  END BLOCK

  ! Test 2: ConvectiveMatrix_ without a coefficient
  BLOCK
    REAL(DFP) :: ans(4, 4)
    INTEGER(I4B) :: nrow, ncol

    CALL ConvectiveMatrix_(test=test, trial=trial, term1=dirs(idir), &
                           term2=DEL_NONE, nrow=nrow, ncol=ncol, ans=ans)
    CALL OK(Matches(ans(1:nrow, 1:ncol), expected), &
            "ConvectiveMatrix_, "//names(idir))
  END BLOCK

  ! Test 3: ConvectiveMatrix with a scalar coefficient
  BLOCK
    REAL(DFP), ALLOCATABLE :: ans(:, :)

    ans = ConvectiveMatrix(test=test, trial=trial, c=c, &
                           crank=TypeFEVariableScalar, &
                           term1=dirs(idir), term2=DEL_NONE)
    CALL OK(Matches(ans, cval * expected), &
            "ConvectiveMatrix with c, "//names(idir))
  END BLOCK

  ! Test 4: ConvectiveMatrix_ with a scalar coefficient
  BLOCK
    REAL(DFP) :: ans(4, 4)
    INTEGER(I4B) :: nrow, ncol

    CALL ConvectiveMatrix_(test=test, trial=trial, c=c, &
                           crank=TypeFEVariableScalar, &
                           term1=dirs(idir), term2=DEL_NONE, &
                           ans=ans, nrow=nrow, ncol=ncol)
    CALL OK(Matches(ans(1:nrow, 1:ncol), cval * expected), &
            "ConvectiveMatrix_ with c, "//names(idir))
  END BLOCK
END DO

CONTAINS

! .TRUE. if a and b have the same shape and the same values
FUNCTION Matches(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = MAXVAL(ABS(a - b)) .LT. tol
END FUNCTION Matches

! 3D element data with one quadrature point of weight wt.
! dN_I/dx_k = I + 10 k
SUBROUTINE OnePointElement(N, obj)
  REAL(DFP), INTENT(IN) :: N(:)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  INTEGER(I4B) :: ii, kk

  obj%nsd = 3
  obj%xidim = 3
  obj%nns = SIZE(N)
  obj%nips = 1
  ALLOCATE (obj%N(obj%nns, 1), obj%dNdXt(obj%nns, 3, 1), &
            obj%ws(1), obj%js(1), obj%thickness(1))
  obj%thickness = 1.0_DFP
  obj%ws = wt
  obj%js = 1.0_DFP
  obj%N(:, 1) = N
  DO kk = 1, 3
    DO ii = 1, obj%nns
      obj%dNdXt(ii, kk, 1) = REAL(ii + 10 * kk, DFP)
    END DO
  END DO
END SUBROUTINE OnePointElement

END PROGRAM main
