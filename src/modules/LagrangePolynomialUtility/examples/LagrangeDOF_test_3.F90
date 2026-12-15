!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Unknown element type gives 0 DOF and an empty degree table.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE LagrangePolynomialUtility, ONLY: LagrangeInDOF
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: unknown = -1

! Test 1: both LagrangeDOF overloads give 0
BLOCK
  CALL OK(LagrangeDOF(order=2_I4B, elemType=unknown) .EQ. 0, &
          "LagrangeDOF with order: 0")
  CALL OK(LagrangeDOF(p=1_I4B, q=1_I4B, r=1_I4B, elemType=unknown) &
          .EQ. 0, "LagrangeDOF with p, q, r: 0")
END BLOCK

! Test 2: LagrangeInDOF gives 0
BLOCK
  CALL OK(LagrangeInDOF(order=3_I4B, elemType=unknown) .EQ. 0, &
          "LagrangeInDOF: 0")
END BLOCK

! Test 3: LagrangeDegree gives a 0 by 0 table
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=2_I4B, elemType=unknown)
  CALL OK(ALLOCATED(degree), "LagrangeDegree: allocated")
  CALL OK(SIZE(degree, 1) .EQ. 0 .AND. SIZE(degree, 2) .EQ. 0, &
          "LagrangeDegree: 0 by 0")
END BLOCK

! Test 4: Vandermonde with an unknown element type has no columns
BLOCK
  REAL(DFP) :: xij(2, 3), ans(3, 4)
  INTEGER(I4B) :: nrow, ncol
  xij = 0.5_DFP
  CALL LagrangeVandermonde_(xij=xij, order=1_I4B, elemType=unknown, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3, "Vandermonde unknown type: nrow = 3")
  CALL OK(ncol .EQ. 0, "Vandermonde unknown type: ncol = 0")
END BLOCK

! Test 5: an exponent table with 4 coordinates fills no column
BLOCK
  REAL(DFP) :: xij(4, 2), ans(2, 3)
  INTEGER(I4B) :: degree(3, 4), nrow, ncol
  xij = 0.5_DFP
  degree = 1
  CALL LagrangeVandermonde_(xij=xij, degree=degree, ans=ans, nrow=nrow, &
                            ncol=ncol)
  CALL OK(nrow .EQ. 2, "Vandermonde 4 coordinates: nrow = 2")
  CALL OK(ncol .EQ. 0, "Vandermonde 4 coordinates: ncol = 0")
END BLOCK
END PROGRAM main
