!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Unscaled Lobatto routines return empty results for n < 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEvalAll_
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoGradientEvalAll_
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoMassMatrix
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansion
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansionAll
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoStiffnessMatrix
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoZeros
IMPLICIT NONE

REAL(DFP), PARAMETER :: sentinel = 7.0_DFP
REAL(DFP), PARAMETER :: x(2) = [-0.5_DFP, 0.25_DFP]
INTEGER(I4B) :: order

! Test 1: the subroutines set the sizes to 0 and leave ans unchanged
DO order = -2, -1
  CALL CheckSubroutines(order)
END DO

! Test 2: n = 0 gives no zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  z = UnscaledLobattoZeros(n=0_I4B)
  CALL OK(SIZE(z) .EQ. 0, "UnscaledLobattoZeros: n=0 is empty")
END BLOCK

! Test 3: the matrix functions return empty matrices for n = -1
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :)
  a = UnscaledLobattoMassMatrix(n=-1_I4B)
  CALL OK(SIZE(a) .EQ. 0, "UnscaledLobattoMassMatrix: n=-1 is empty")
  a = UnscaledLobattoStiffnessMatrix(n=-1_I4B)
  CALL OK(SIZE(a) .EQ. 0, &
          "UnscaledLobattoStiffnessMatrix: n=-1 is empty")
  a = UnscaledLobattoMonomialExpansionAll(n=-1_I4B)
  CALL OK(SIZE(a, 2) .EQ. 0, &
          "UnscaledLobattoMonomialExpansionAll: n=-1 has no columns")
END BLOCK

! Test 4: UnscaledLobattoMonomialExpansion returns zeros for n = -1
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  c = UnscaledLobattoMonomialExpansion(n=-1_I4B)
  CALL OK(SIZE(c) .EQ. 2, "UnscaledLobattoMonomialExpansion: n=-1 size")
  CALL OK(ALL(c .EQ. 0.0_DFP), &
          "UnscaledLobattoMonomialExpansion: n=-1 zeros")
END BLOCK

CONTAINS

SUBROUTINE CheckSubroutines(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: v(3), m(2, 3)
  INTEGER(I4B) :: tsize, nrow, ncol

  v = sentinel
  CALL UnscaledLobattoEvalAll_(n=n, x=0.5_DFP, ans=v, tsize=tsize)
  CALL OK(tsize .EQ. 0 .AND. ALL(v .EQ. sentinel), &
          "UnscaledLobattoEvalAll1_: n < 0")

  m = sentinel
  CALL UnscaledLobattoEvalAll_(n=n, x=x, ans=m, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0 .AND. ALL(m .EQ. sentinel), &
          "UnscaledLobattoEvalAll2_: n < 0")

  v = sentinel
  CALL UnscaledLobattoGradientEvalAll_(n=n, x=0.5_DFP, ans=v, tsize=tsize)
  CALL OK(tsize .EQ. 0 .AND. ALL(v .EQ. sentinel), &
          "UnscaledLobattoGradientEvalAll1_: n < 0")

  m = sentinel
  CALL UnscaledLobattoGradientEvalAll_(n=n, x=x, ans=m, nrow=nrow, &
                                       ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0 .AND. ALL(m .EQ. sentinel), &
          "UnscaledLobattoGradientEvalAll2_: n < 0")
END SUBROUTINE CheckSubroutines

END PROGRAM main
