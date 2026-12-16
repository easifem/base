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
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj

! Test 1: line, order 3, Gauss-Legendre on [-1, 1]
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="BIUNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 2: line on the unit domain [0, 1], no xij
! The weights must sum to the length 1.
BLOCK
  CALL Initiate(obj=obj, elemType=Line2, domainName="UNIT", &
                order=3_I4B, quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 3: quadrangle, order 2, Gauss-Legendre on [-1, 1]^2
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                order=2_I4B, quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 4: quadrangle from nips, 3 points in each direction
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                nips=[3_I4B], quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 5: unit triangle, order 2
BLOCK
  CALL Initiate(obj=obj, elemType=Triangle3, domainName="UNIT", &
                order=2_I4B, quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 6: hexahedron, order 1, one point on [-1, 1]^3
BLOCK
  CALL Initiate(obj=obj, elemType=Hexahedron8, domainName="BIUNIT", &
                order=1_I4B, quadratureType=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

END PROGRAM main
