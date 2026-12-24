!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate from element type, order and nips

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj

! Test 1: line, order 3, Gauss-Legendre on [-1, 1]
BLOCK
  REAL(DFP) :: x(2), w(2)

  CALL Initiate(obj=obj, elemType=Line2, domainName="BIUNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre)

  CALL OK(obj%txi .EQ. 1_I4B, "Initiate9 line: txi")
  CALL OK(obj%ncol .EQ. 2_I4B, &
          "Initiate9 line: two points for order 3")

  x = obj%points(1, 1:obj%ncol)
  w = obj%points(2, 1:obj%ncol)
  CALL OK(ABS(SUM(w) - 2.0_DFP) .LT. tol, &
          "Initiate9 line: weights sum to 2")
  CALL OK(ABS(SUM(w * x**2) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "Initiate9 line: integral of x**2 is exact")
  CALL OK(ABS(SUM(w * x**3)) .LT. tol, &
          "Initiate9 line: integral of x**3 is exact")
END BLOCK

! Test 2: line on the unit domain [0, 1], no xij
! The weights must sum to the length 1.
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="UNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre)

  CALL OK(ABS(SUM(obj%points(2, 1:obj%ncol)) - 1.0_DFP) .LT. tol, &
          "Initiate9 line UNIT: weights sum to 1")
  CALL OK(ALL(obj%points(1, 1:obj%ncol) .GT. 0.0_DFP), &
          "Initiate9 line UNIT: points lie in (0, 1)")
END BLOCK

! Test 3: quadrangle, order 2, Gauss-Legendre on [-1, 1]^2
BLOCK
  INTEGER(I4B) :: n

  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                order=2_I4B, quadratureType=qp%GaussLegendre)

  n = obj%ncol
  CALL OK(obj%txi .EQ. 2_I4B, "Initiate9 quadrangle: txi")
  CALL OK(n .EQ. 4_I4B, "Initiate9 quadrangle: 2 x 2 points")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol)) - 4.0_DFP) .LT. tol, &
          "Initiate9 quadrangle: weights sum to 4")
  CALL OK(ABS(SUM(obj%points(3, 1:n) * obj%points(1, 1:n)**2 * &
                  obj%points(2, 1:n)**2) - 4.0_DFP / 9.0_DFP) .LT. tol, &
          "Initiate9 quadrangle: integral of x**2 y**2 is exact")
END BLOCK

! Test 4: quadrangle from nips, 3 points in each direction
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                nips=[3_I4B], quadratureType=qp%GaussLegendre)

  CALL OK(obj%ncol .EQ. 9_I4B, &
          "Initiate10 quadrangle: 3 x 3 points")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol)) - 4.0_DFP) .LT. tol, &
          "Initiate10 quadrangle: weights sum to 4")
END BLOCK

! Test 5: unit triangle, order 2
BLOCK
  CALL Initiate(obj=obj, elemType=Triangle3, domainName="UNIT", &
                order=2_I4B, quadratureType=qp%GaussLegendre)

  CALL OK(obj%txi .EQ. 2_I4B, "Initiate9 triangle: txi")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol)) - 0.5_DFP) .LT. tol, &
          "Initiate9 triangle: weights sum to the area 1/2")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol) * obj%points(1, 1:obj%ncol)) - &
              1.0_DFP / 6.0_DFP) .LT. tol, &
          "Initiate9 triangle: integral of x is exact")
END BLOCK

! Test 6: hexahedron, order 1, one point on [-1, 1]^3
BLOCK
  CALL Initiate(obj=obj, elemType=Hexahedron8, domainName="BIUNIT", &
                order=1_I4B, quadratureType=qp%GaussLegendre)

  CALL OK(obj%txi .EQ. 3_I4B, "Initiate9 hexahedron: txi")
  CALL OK(obj%ncol .EQ. 1_I4B, &
          "Initiate9 hexahedron: one point")
  CALL OK(ABS(obj%points(4, 1) - 8.0_DFP) .LT. tol, &
          "Initiate9 hexahedron: weight is the volume 8")
  CALL OK(ALL(ABS(obj%points(1:3, 1)) .LT. tol), &
          "Initiate9 hexahedron: point is the center")
END BLOCK

END PROGRAM main
