!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Hexahedron and LagrangeCoeff_Hexahedron_
! without basisType, the default is the monomial basis

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: one order in all directions, without basisType
BLOCK
  REAL(DFP) :: xij(3, 8), c0(8, 8), c(8, 8), ans(10, 10)
  INTEGER(I4B) :: nrow, ncol

  xij = EquidistancePoint_Hexahedron(order=1_I4B)
  c0 = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij, &
                                basisType=poly%monomial)

  c = LagrangeCoeff_Hexahedron(order=1_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(c - c0)) .LT. tol, "order=1: monomial by default")

  CALL LagrangeCoeff_Hexahedron_(order=1_I4B, xij=xij, ans=ans, &
                                 nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, &
          "subroutine order=1: nrow=8, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:8, 1:8) - c0)) .LT. tol, &
          "subroutine order=1: monomial by default")
END BLOCK

! Test 2: a different order in each direction, without basisType1..3
BLOCK
  REAL(DFP) :: xij(3, 12), c0(12, 12), c(12, 12), ans(14, 14)
  INTEGER(I4B) :: nrow, ncol

  xij = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  c0 = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                basisType1=poly%monomial, &
                                basisType2=poly%monomial, &
                                basisType3=poly%monomial)

  c = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(c - c0)) .LT. tol, &
          "p=2,q=1,r=1: monomial by default")

  CALL LagrangeCoeff_Hexahedron_(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                 ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 12 .AND. ncol .EQ. 12, &
          "subroutine p=2,q=1,r=1: nrow=12, ncol=12")
  CALL OK(MAXVAL(ABS(ans(1:12, 1:12) - c0)) .LT. tol, &
          "subroutine p=2,q=1,r=1: monomial by default")
END BLOCK

! Test 3: Legendre in x, the default in y and z
BLOCK
  REAL(DFP) :: xij(3, 12), c0(12, 12), c(12, 12)

  xij = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  c0 = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                basisType1=poly%legendre, &
                                basisType2=poly%monomial, &
                                basisType3=poly%monomial)

  c = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                               basisType1=poly%legendre)
  CALL OK(MAXVAL(ABS(c - c0)) .LT. tol, &
          "basisType1=Legendre: monomial by default in y and z")
END BLOCK

END PROGRAM main
