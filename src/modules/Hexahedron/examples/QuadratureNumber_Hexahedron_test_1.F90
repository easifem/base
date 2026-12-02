!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing QuadratureNumber_Hexahedron, number of quadrature
! points in each direction

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Gauss-Legendre, n points integrate order 2n - 1 exactly
BLOCK
  INTEGER(I4B) :: n(3)

  n = QuadratureNumber_Hexahedron(p=1_I4B, q=3_I4B, r=5_I4B, &
                                  quadType1=qpopt%GaussLegendre, &
                                  quadType2=qpopt%GaussLegendre, &
                                  quadType3=qpopt%GaussLegendre)
  CALL OK(ALL(n .EQ. [1, 2, 3]), "Gauss-Legendre, orders 1,3,5: 1,2,3")
END BLOCK

! Test 2: a different point type in each direction
! Gauss-Legendre-Lobatto, n points integrate order 2n - 3 exactly
BLOCK
  INTEGER(I4B) :: n(3)

  n = QuadratureNumber_Hexahedron(p=3_I4B, q=3_I4B, r=3_I4B, &
                                  quadType1=qpopt%GaussLegendre, &
                                  quadType2=qpopt%GaussLegendreLobatto, &
                                  quadType3=qpopt%GaussLegendre)
  CALL OK(ALL(n .EQ. [2, 3, 2]), "GL, GLL, GL with order 3: 2,3,2")
END BLOCK

END PROGRAM main
