!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: EvalAllOrthopol for Monomial with n < 0 gives no columns

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: EvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: EvalAllOrthopol_
USE OrthogonalPolynomialUtility, ONLY: GradientEvalAllOrthopol_
USE OrthogonalPolynomialUtility, ONLY: LaplacianEvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: the function form returns an array with no columns
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)

  y = EvalAllOrthopol(n=-1_I4B, x=x, orthopol=poly%Monomial)
  CALL OK(SIZE(y, 1) .EQ. 3 .AND. SIZE(y, 2) .EQ. 0, &
          "function, Monomial, n = -1: no columns")
END BLOCK

! Test 2: the subroutine sets nrow = ncol = 0 and does not change ans
BLOCK
  REAL(DFP) :: ans(3, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = 7.0_DFP
  CALL EvalAllOrthopol_(n=-1_I4B, x=x, orthopol=poly%Monomial, ans=ans, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "Monomial, n = -1: sizes 0")
  CALL OK(ALL(ans .EQ. 7.0_DFP), "Monomial, n = -1: ans not changed")
END BLOCK

! Test 3: gradient and Laplacian also set nrow = ncol = 0
BLOCK
  REAL(DFP) :: ans(3, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL GradientEvalAllOrthopol_(n=-1_I4B, x=x, orthopol=poly%Monomial, &
                                ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "gradient, Monomial, n = -1: sizes 0")

  CALL LaplacianEvalAllOrthopol_(n=-1_I4B, x=x, orthopol=poly%Monomial, &
                                 ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "Laplacian, Monomial, n = -1: sizes 0")
END BLOCK

END PROGRAM main
