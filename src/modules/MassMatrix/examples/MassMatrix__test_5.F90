!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MassMatrix_ with a vector density, no allocation
!
! The test function is linear on [0, 2] and the trial function is
! constant. With a 2-point Gauss rule the scalar mass matrix is
! m = [1; 1]. The vector density v has 2 components.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: v(2) = [2.0_DFP, 3.0_DFP]
TYPE(ElemShapeData_) :: test, trial
TYPE(FEVariable_) :: rho
REAL(DFP) :: ans(5, 3), expected(4, 2)
INTEGER(I4B) :: nrow, ncol, opt
INTEGER(I4B), PARAMETER :: rows(4) = [4, 2, 4, 4]
INTEGER(I4B), PARAMETER :: cols(4) = [1, 2, 2, 2]

CALL LineElement(2, test)
CALL LineElement(1, trial)
rho = QuadratureVariable(v, Vector, Constant)

! Test 1: size of the result, the rest of ans is not changed
DO opt = 1, 4
  ans = -1.0_DFP
  CALL MassMatrix_(test=test, trial=trial, rho=rho, rhorank=Vector, &
                   opt=opt, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. rows(opt) .AND. ncol .EQ. cols(opt), "nrow, ncol")
  CALL OK(ALL(ABS(ans(rows(opt) + 1:, :) + 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, cols(opt) + 1:) + 1.0_DFP) .LT. tol), &
          "rest of ans is not changed")

  ! Test 2: values of each layout
  expected = Layout(opt)
  CALL OK(ALL(ABS(ans(1:rows(opt), 1:cols(opt)) - &
                  expected(1:rows(opt), 1:cols(opt))) .LT. tol), &
          "values of the layout")
END DO

! Test 3: a value of opt that is not valid leaves ans unchanged
ans = -1.0_DFP
CALL MassMatrix_(test=test, trial=trial, rho=rho, rhorank=Vector, &
                 opt=0, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0 .AND. &
        ALL(ABS(ans + 1.0_DFP) .LT. tol), "opt=0: nothing is written")

CONTAINS

! Expected matrix of each layout, in the first rows and columns.
! Each block has 2 rows and 1 column.
FUNCTION Layout(opt0) RESULT(mat)
  INTEGER(I4B), INTENT(IN) :: opt0
  REAL(DFP) :: mat(4, 2)

  mat = 0.0_DFP
  SELECT CASE (opt0)
  CASE (1)
    mat(:, 1) = [v(1), v(1), v(2), v(2)]
  CASE (2)
    mat(1:2, 1) = v(1)
    mat(1:2, 2) = v(2)
  CASE (3)
    mat(1:2, 1) = v(1)
    mat(3:4, 2) = v(2)
  CASE DEFAULT
    mat(:, 1) = v(1) * [v(1), v(1), v(2), v(2)]
    mat(:, 2) = v(2) * [v(1), v(1), v(2), v(2)]
  END SELECT
END FUNCTION Layout

! Line element [0, 2] with a 2-point Gauss rule.
! The shape functions are constant if nns is 1 and linear if nns is 2.
SUBROUTINE LineElement(nns, esd)
  INTEGER(I4B), INTENT(IN) :: nns
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 1
  esd%xidim = 1
  esd%nns = nns
  esd%nips = 2
  ALLOCATE (esd%N(nns, 2), esd%ws(2), esd%js(2), esd%thickness(2))
  esd%ws = 1.0_DFP
  esd%js = 1.0_DFP
  esd%thickness = 1.0_DFP
  esd%N = 1.0_DFP
  IF (nns .EQ. 2) THEN
    esd%N(1, :) = 0.5_DFP * (1.0_DFP - xi)
    esd%N(2, :) = 0.5_DFP * (1.0_DFP + xi)
  END IF
END SUBROUTINE LineElement

END PROGRAM main
