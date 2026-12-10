!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeCoeff returns zeros for prisms and pyramids, which
! are not supported yet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6)

xij = RESHAPE([0, 0, -1, 1, 0, -1, 0, 1, -1, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])

! Test 1: coefficients of one polynomial are zeros for a prism
BLOCK
  REAL(DFP) :: c(6)
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, i=1_I4B, xij=xij)
  CALL OK(ALL(c .EQ. 0.0_DFP), "Prism, one polynomial: zeros")
END BLOCK

! Test 2: coefficients of all polynomials are zeros for a prism
BLOCK
  REAL(DFP) :: c(6, 6)
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, xij=xij)
  CALL OK(ALL(c .EQ. 0.0_DFP), "Prism, all polynomials: zeros")
END BLOCK

! Test 3: the subroutines report zero sizes for a pyramid
BLOCK
  REAL(DFP) :: c1(5), c2(5, 5)
  INTEGER(I4B) :: tsize, nrow, ncol
  CALL LagrangeCoeff_(order=1_I4B, elemType=Pyramid, i=1_I4B, &
                      xij=xij(:, 1:5), ans=c1, tsize=tsize)
  CALL OK(tsize .EQ. 0_I4B, "Pyramid, one polynomial: tsize=0")
  CALL LagrangeCoeff_(order=1_I4B, elemType=Pyramid, xij=xij(:, 1:5), &
                      ans=c2, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, &
          "Pyramid, all polynomials: nrow=ncol=0")
END BLOCK

END PROGRAM main
