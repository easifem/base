!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate with a different order or nips per direction

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadraturePoint_) :: obj

! Test 1: quadrangle, order 1 in x and order 3 in y
! Gauss-Legendre needs 1 point in x and 2 points in y.
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                p=1_I4B, q=3_I4B, r=0_I4B, &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 2: quadrangle, 2 points in x and 3 points in y
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                nipsx=[2_I4B], nipsy=[3_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 3: hexahedron, 2, 3 and 1 points in x, y and z
BLOCK
  CALL Initiate(obj=obj, elemType=Hexahedron8, domainName="BIUNIT", &
                nipsx=[2_I4B], nipsy=[3_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

END PROGRAM main
