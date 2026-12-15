!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: GradientEvalAllOrthopol with an unknown family or a missing
!   parameter

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: GradientEvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: GradientEvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: an unknown family sets nrow = ncol = 0, ans is not changed
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol

  ans = 7.0_DFP
  CALL GradientEvalAllOrthopol_(n=2_I4B, x=x, orthopol=poly%hierarchical, &
                                ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "hierarchical: nrow = ncol = 0")
  CALL OK(ALL(ans .EQ. 7.0_DFP), "hierarchical: ans not changed")
END BLOCK

! Test 2: Jacobi without alpha and beta sets nrow = ncol = 0
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL GradientEvalAllOrthopol_(n=2_I4B, x=x, orthopol=poly%Jacobi, &
                                ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "Jacobi without alpha: sizes 0")
END BLOCK

! Test 3: Ultraspherical without lambda sets nrow = ncol = 0
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL GradientEvalAllOrthopol_(n=2_I4B, x=x, &
                                orthopol=poly%Ultraspherical, ans=ans, &
                                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "Ultraspherical without lambda: sizes 0")
END BLOCK

! Test 4: the function returns zeros in these cases
BLOCK
  REAL(DFP) :: y(3, 3)

  y = GradientEvalAllOrthopol(n=2_I4B, x=x, orthopol=poly%lagrange)
  CALL OK(ALL(y .EQ. 0.0_DFP), "function, lagrange: zeros")

  y = GradientEvalAllOrthopol(n=2_I4B, x=x, orthopol=poly%Ultraspherical)
  CALL OK(ALL(y .EQ. 0.0_DFP), &
          "function, Ultraspherical without lambda: zeros")
END BLOCK

END PROGRAM main
