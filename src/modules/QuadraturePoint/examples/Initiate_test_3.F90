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

  CALL OK(obj%txi .EQ. 2_I4B, "Initiate11 quadrangle: txi")
  CALL OK(obj%ncol .EQ. 2_I4B, &
          "Initiate11 quadrangle: 1 x 2 points")
  CALL OK(ALL(ABS(obj%points(1, 1:obj%ncol)) .LT. tol), &
          "Initiate11 quadrangle: x is the mid point")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol)) - 4.0_DFP) .LT. tol, &
          "Initiate11 quadrangle: weights sum to 4")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol) &
                  * obj%points(2, 1:obj%ncol)**2) - &
              4.0_DFP / 3.0_DFP) .LT. tol, &
          "Initiate11 quadrangle: integral of y**2 is exact")
END BLOCK

! Test 2: quadrangle, 2 points in x and 3 points in y
BLOCK
  CALL Initiate(obj=obj, elemType=Quadrangle4, domainName="BIUNIT", &
                nipsx=[2_I4B], nipsy=[3_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)

  CALL OK(obj%ncol .EQ. 6_I4B, &
          "Initiate12 quadrangle: 2 x 3 points")
  CALL OK(ABS(SUM(obj%points(3, 1:obj%ncol)) - 4.0_DFP) .LT. tol, &
          "Initiate12 quadrangle: weights sum to 4")
END BLOCK

! Test 3: hexahedron, 2, 3 and 1 points in x, y and z
BLOCK
  CALL Initiate(obj=obj, elemType=Hexahedron8, domainName="BIUNIT", &
                nipsx=[2_I4B], nipsy=[3_I4B], nipsz=[1_I4B], &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)

  CALL OK(obj%txi .EQ. 3_I4B, "Initiate12 hexahedron: txi")
  CALL OK(obj%ncol .EQ. 6_I4B, &
          "Initiate12 hexahedron: 2 x 3 x 1 points")
  CALL OK(ABS(SUM(obj%points(4, 1:obj%ncol)) - 8.0_DFP) .LT. tol, &
          "Initiate12 hexahedron: weights sum to 8")
  CALL OK(ALL(ABS(obj%points(3, 1:obj%ncol)) .LT. tol), &
          "Initiate12 hexahedron: z is the mid point")
END BLOCK

END PROGRAM main
