!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetTotalQuadraturePoints of an object and of an element

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre

! Test 1: number of points stored in an object
BLOCK
  TYPE(QuadraturePoint_) :: obj

  CALL Initiate(obj=obj, tXi=2_I4B, tpoints=7_I4B)
  CALL OK(GetTotalQuadraturePoints(obj) .EQ. 7_I4B, &
          "GetTotalQuadraturePoints1: number of columns")
END BLOCK

! Test 2: line, Gauss-Legendre needs 1 + order / 2 points
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalQuadraturePoints(elemType=Line2, p=5_I4B, q=0_I4B, &
                               r=0_I4B, quadratureType1=gl, &
                               quadratureType2=gl, quadratureType3=gl)
  CALL OK(n .EQ. 3_I4B, "GetTotalQuadraturePoints2: line, order 5")
END BLOCK

! Test 3: quadrangle, order 2 in x and order 4 in y
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalQuadraturePoints(elemType=Quadrangle4, p=2_I4B, &
                               q=4_I4B, r=0_I4B, quadratureType1=gl, &
                               quadratureType2=gl, quadratureType3=gl)
  CALL OK(n .EQ. 6_I4B, "GetTotalQuadraturePoints2: quadrangle 2 x 3")
END BLOCK

! Test 4: hexahedron, order 2, 3 and 4 in x, y and z
BLOCK
  INTEGER(I4B) :: n

  n = GetTotalQuadraturePoints(elemType=Hexahedron8, p=2_I4B, &
                               q=3_I4B, r=4_I4B, quadratureType1=gl, &
                               quadratureType2=gl, quadratureType3=gl)
  CALL OK(n .EQ. 12_I4B, &
          "GetTotalQuadraturePoints2: hexahedron 2 x 2 x 3")
END BLOCK

! Test 5: triangle, the count matches the points built by Initiate
BLOCK
  TYPE(QuadraturePoint_) :: obj
  INTEGER(I4B) :: n

  CALL Initiate(obj=obj, elemType=Triangle3, domainName="UNIT", &
                order=4_I4B, quadratureType=gl)
  n = GetTotalQuadraturePoints(elemType=Triangle3, p=4_I4B, q=4_I4B, &
                               r=4_I4B, quadratureType1=gl, &
                               quadratureType2=gl, quadratureType3=gl)
  CALL OK(n .EQ. SIZE(obj%points, 2), &
          "GetTotalQuadraturePoints2: triangle matches Initiate")
END BLOCK

END PROGRAM main
