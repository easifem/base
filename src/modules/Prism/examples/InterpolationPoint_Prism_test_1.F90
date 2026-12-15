!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing InterpolationPoint_Prism for several point types
!
! Fekete points are not available; that test prints an error to stderr.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism_
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: equidistant points are the same as EquidistancePoint_Prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  x = InterpolationPoint_Prism(order=3_I4B, ipType=ipopt%Equidistance, &
                               layout="VEFC")
  y = EquidistancePoint_Prism(order=3_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 40]), "Equidistance: shape is (3, 40)")
  CALL OK(ALL(ABS(x - y) .LT. tol), "Equidistance: same points")
END BLOCK

! Test 2: Gauss-Legendre-Lobatto points of order 2 are equidistant
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  x = InterpolationPoint_Prism(order=2_I4B, &
                               ipType=ipopt%GaussLegendreLobatto, &
                               layout="VEFC")
  y = EquidistancePoint_Prism(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 18]), "GLL order 2: shape is (3, 18)")
  CALL OK(ALL(ABS(x - y) .LT. tol), "GLL order 2: equidistant points")
END BLOCK

! Test 3: Gauss-Legendre-Lobatto points of order 3 on the vertical edge
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: z1, z2
  x = InterpolationPoint_Prism(order=3_I4B, &
                               ipType=ipopt%GaussLegendreLobatto, &
                               layout="VEFC")
  z1 = 0.5_DFP * (1.0_DFP - 1.0_DFP / SQRT(5.0_DFP))
  z2 = 0.5_DFP * (1.0_DFP + 1.0_DFP / SQRT(5.0_DFP))
  CALL OK(ALL(ABS(x(:, 1:6) - RefCoord_Prism("UNIT")) .LT. tol), &
          "GLL order 3: vertices")
  ! nodes 11 and 12 lie inside edge 3, from vertex 1 to vertex 4
  CALL OK(ALL(ABS(x(:, 11) - [0.0_DFP, 0.0_DFP, z1]) .LT. tol), &
          "GLL order 3: node 11")
  CALL OK(ALL(ABS(x(:, 12) - [0.0_DFP, 0.0_DFP, z2]) .LT. tol), &
          "GLL order 3: node 12")
  ! nodes 7 and 8 lie inside edge 1, from vertex 1 to vertex 2
  CALL OK(ALL(ABS(x(:, 7) - [z1, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "GLL order 3: node 7")
  CALL OK(ALL(ABS(x(:, 8) - [z2, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "GLL order 3: node 8")
END BLOCK

! Test 4: the centre point type gives the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint_Prism(order=2_I4B, ipType=ipopt%Center, &
                               layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "Center: shape is (3, 1)")
  CALL OK(ALL(ABS(x(:, 1) - [1.0_DFP / 3.0_DFP, 1.0_DFP / 3.0_DFP, &
                             0.5_DFP]) .LT. tol), "Center: centroid")
END BLOCK

! Test 5: Fekete points are not available
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint_Prism(order=2_I4B, ipType=ipopt%Feket, &
                               layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 0]), "Feket: shape is (3, 0)")
END BLOCK

! Test 6: the subroutine maps the points to the biunit prism
BLOCK
  REAL(DFP) :: ans(3, 40)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol
  x = InterpolationPoint_Prism(order=3_I4B, &
                               ipType=ipopt%GaussLegendreLobatto, &
                               layout="VEFC")
  CALL InterpolationPoint_Prism_(order=3_I4B, &
                                 ipType=ipopt%GaussLegendreLobatto, &
                                 ans=ans, nrow=nrow, ncol=ncol, &
                                 layout="VEFC", &
                                 xij=RefCoord_Prism("BIUNIT"))
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 40, "subroutine: nrow and ncol")
  CALL OK(ALL(ABS(ans - (2.0_DFP * x - 1.0_DFP)) .LT. tol), &
          "subroutine: points on the biunit prism")
END BLOCK

END PROGRAM main
