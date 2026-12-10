!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Hexahedron and LagrangeCoeff_Hexahedron_
! with the hierarchical basis

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: one order in all directions
! The basis at the nodes times the coefficients is the identity matrix
BLOCK
  REAL(DFP) :: xij(3, 27), v(27, 27), c(27, 27), ans(30, 30)
  INTEGER(I4B) :: nrow, ncol

  xij = EquidistancePoint_Hexahedron(order=2_I4B)
  v = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xij)

  c = LagrangeCoeff_Hexahedron(order=2_I4B, xij=xij, &
                               basisType=poly%hierarchical)
  CALL OK(IsIdentity(MATMUL(v, c)), "order=2: identity at nodes")

  ans = 0.0_DFP
  CALL LagrangeCoeff_Hexahedron_(order=2_I4B, xij=xij, &
                                 basisType=poly%hierarchical, ans=ans, &
                                 nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 27 .AND. ncol .EQ. 27, &
          "subroutine order=2: nrow=27, ncol=27")
  CALL OK(IsIdentity(MATMUL(v, ans(1:27, 1:27))), &
          "subroutine order=2: identity at nodes")
END BLOCK

! Test 2: a different order in each direction
BLOCK
  REAL(DFP) :: xij(3, 24), v(24, 24), c(24, 24), ans(26, 26)
  INTEGER(I4B) :: nrow, ncol

  xij = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=3_I4B)
  v = HeirarchicalBasis_Hexahedron(p=2_I4B, q=1_I4B, r=3_I4B, xij=xij)

  c = LagrangeCoeff_Hexahedron(p=2_I4B, q=1_I4B, r=3_I4B, xij=xij, &
                               basisType1=poly%hierarchical, &
                               basisType2=poly%hierarchical, &
                               basisType3=poly%hierarchical)
  CALL OK(IsIdentity(MATMUL(v, c)), "p=2,q=1,r=3: identity at nodes")

  ans = 0.0_DFP
  CALL LagrangeCoeff_Hexahedron_(p=2_I4B, q=1_I4B, r=3_I4B, xij=xij, &
                                 basisType1=poly%hierarchical, &
                                 basisType2=poly%hierarchical, &
                                 basisType3=poly%hierarchical, &
                                 ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 24 .AND. ncol .EQ. 24, &
          "subroutine p=2,q=1,r=3: nrow=24, ncol=24")
  CALL OK(IsIdentity(MATMUL(v, ans(1:24, 1:24))), &
          "subroutine p=2,q=1,r=3: identity at nodes")
END BLOCK

CONTAINS

! Returns true if a is the identity matrix
FUNCTION IsIdentity(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :)
  !! square matrix
  LOGICAL :: ans
  !! true if `a` is the identity matrix
  REAL(DFP) :: b(SIZE(a, 1), SIZE(a, 2))
  INTEGER(I4B) :: ii

  b = a
  DO ii = 1, SIZE(a, 1)
    b(ii, ii) = b(ii, ii) - 1.0_DFP
  END DO
  ans = MAXVAL(ABS(b)) .LT. tol
END FUNCTION IsIdentity

END PROGRAM main
