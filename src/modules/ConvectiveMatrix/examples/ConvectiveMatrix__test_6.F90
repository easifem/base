!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: ConvectiveMatrix_ with positional arguments
!
! All forms of ConvectiveMatrix_ end with `term1, term2, opt, ans, nrow,
! ncol`. The same positional call works with and without a coefficient.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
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
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: m1d(2, 2)

! 1D linear element of length 2, one Gauss point at the center
elemsd%nsd = 1
elemsd%xidim = 1
elemsd%nns = 2
elemsd%nips = 1
ALLOCATE (elemsd%N(2, 1), elemsd%dNdXt(2, 1, 1), elemsd%ws(1), &
          elemsd%js(1), elemsd%thickness(1))
elemsd%N = 0.5_DFP
elemsd%dNdXt(:, 1, 1) = [-0.5_DFP, 0.5_DFP]
elemsd%ws = 2.0_DFP
elemsd%js = 1.0_DFP
elemsd%thickness = 1.0_DFP

! int N_I dN_J/dx dx
m1d = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])

! Test 1: no coefficient, two diagonal copies
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL ConvectiveMatrix_(elemsd, elemsd, DEL_NONE, DEL_X, 2, ans, &
                         nrow, ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "no coefficient: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - m1d)) .LT. tol .AND. &
          MAXVAL(ABS(ans(3:4, 3:4) - m1d)) .LT. tol, &
          "no coefficient: diagonal blocks")
END BLOCK

! Test 2: scalar coefficient, two diagonal copies
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol
  TYPE(FEVariable_) :: c

  c = NodalVariable(3.0_DFP, TypeFEVariableScalar, TypeFEVariableConstant)
  CALL ConvectiveMatrix_(elemsd, elemsd, c, TypeFEVariableScalar, &
                         DEL_NONE, DEL_X, 2, ans, nrow, ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "scalar c: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - 3.0_DFP * m1d)) .LT. tol .AND. &
          MAXVAL(ABS(ans(3:4, 3:4) - 3.0_DFP * m1d)) .LT. tol, &
          "scalar c: diagonal blocks")
END BLOCK

END PROGRAM main
