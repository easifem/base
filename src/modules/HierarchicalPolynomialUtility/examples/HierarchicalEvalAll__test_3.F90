!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: faceOrder and faceOrient with one row.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE HierarchicalPolynomialUtility, ONLY: HierarchicalEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: x(2, 3)
REAL(DFP) :: y1(3, 20), y3(3, 20)
INTEGER(I4B) :: nr1, nc1, nr3, nc3

! The routine reads row 1 of faceOrder and faceOrient only.
! One row must give the same result as three rows.

! Test 1: Triangle, cellOrder 3 and edge order 2
BLOCK
  INTEGER(I4B) :: forder1(1, 3), forient1(1, 3)
  INTEGER(I4B) :: forder3(3, 3), forient3(3, 3)

  x(:, 1) = [0.2_DFP, 0.3_DFP]
  x(:, 2) = [0.5_DFP, 0.1_DFP]
  x(:, 3) = [0.1_DFP, 0.6_DFP]
  forder1 = 2
  forient1 = 1
  forder3 = 2
  forient3 = 1

  CALL HierarchicalEvalAll_(elemType=Triangle, xij=x, ans=y1, &
    nrow=nr1, ncol=nc1, domainName="UNIT", cellOrder=[3_I4B], &
    faceOrder=forder1, edgeOrder=[1_I4B], cellOrient=[0_I4B, 1_I4B], &
    faceOrient=forient1, edgeOrient=[1_I4B])

  CALL HierarchicalEvalAll_(elemType=Triangle, xij=x, ans=y3, &
    nrow=nr3, ncol=nc3, domainName="UNIT", cellOrder=[3_I4B], &
    faceOrder=forder3, edgeOrder=[1_I4B], cellOrient=[0_I4B, 1_I4B], &
    faceOrient=forient3, edgeOrient=[1_I4B])

  ! 3 vertex, 3 edge and 1 cell functions
  CALL OK(nr1 == 3 .AND. nc1 == 7, "Triangle: sizes with one row")
  CALL OK(MAXVAL(ABS(y1(1:3, 1:7) - y3(1:3, 1:7))) < tol, &
          "Triangle: one row gives the same values as three rows")
END BLOCK

! Test 2: Quadrangle, cellOrder [2, 2] and edge order 2
BLOCK
  INTEGER(I4B) :: forder1(1, 4), forient1(1, 4)
  INTEGER(I4B) :: forder3(3, 4), forient3(3, 4)

  x(:, 1) = [-0.5_DFP, 0.2_DFP]
  x(:, 2) = [0.3_DFP, -0.7_DFP]
  x(:, 3) = [0.8_DFP, 0.4_DFP]
  forder1 = 2
  forient1 = 1
  forder3 = 2
  forient3 = 1

  CALL HierarchicalEvalAll_(elemType=Quadrangle, xij=x, ans=y1, &
    nrow=nr1, ncol=nc1, domainName="BIUNIT", cellOrder=[2_I4B, 2_I4B], &
    faceOrder=forder1, edgeOrder=[1_I4B], &
    cellOrient=[1_I4B, 1_I4B, 1_I4B], faceOrient=forient1, &
    edgeOrient=[1_I4B])

  CALL HierarchicalEvalAll_(elemType=Quadrangle, xij=x, ans=y3, &
    nrow=nr3, ncol=nc3, domainName="BIUNIT", cellOrder=[2_I4B, 2_I4B], &
    faceOrder=forder3, edgeOrder=[1_I4B], &
    cellOrient=[1_I4B, 1_I4B, 1_I4B], faceOrient=forient3, &
    edgeOrient=[1_I4B])

  ! 4 vertex, 4 edge and 1 cell functions
  CALL OK(nr1 == 3 .AND. nc1 == 9, "Quadrangle: sizes with one row")
  CALL OK(MAXVAL(ABS(y1(1:3, 1:9) - y3(1:3, 1:9))) < tol, &
          "Quadrangle: one row gives the same values as three rows")
END BLOCK

END PROGRAM main
