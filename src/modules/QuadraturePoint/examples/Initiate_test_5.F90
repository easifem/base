!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing Initiate from a reference element and one order
!   per direction

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: quadrangle, order 2 in x and order 4 in y
BLOCK
  TYPE(QuadraturePoint_) :: obj
  TYPE(ReferenceQuadrangle_) :: refElem
  REAL(DFP) :: integral

  refElem = ReferenceQuadrangle(nsd=2_I4B, domainName="BIUNIT")

  CALL Initiate(obj=obj, refElem=refElem, p=2_I4B, q=4_I4B, r=0_I4B, &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)

  CALL OK(SIZE(obj%points, 2) .EQ. 6_I4B, "quadrangle: 2 x 3 points")
  CALL OK(obj%txi .EQ. SIZE(obj%points, 1) - 1, &
          "quadrangle: txi is SIZE(points, 1) - 1")

  ! integral of x^2 y^4 over [-1, 1]^2 is (2/3) * (2/5)
  integral = SUM(obj%points(1, :)**2 * obj%points(2, :)**4 &
                 * obj%points(obj%txi + 1, :))
  CALL OK(ABS(integral - 4.0_DFP / 15.0_DFP) .LT. tol, &
          "quadrangle: integrates x^2 y^4")
END BLOCK

! Test 2: hexahedron, order 2 in x, order 4 in y and order 0 in z
BLOCK
  TYPE(QuadraturePoint_) :: obj
  TYPE(ReferenceHexahedron_) :: refElem
  REAL(DFP) :: integral

  refElem = ReferenceHexahedron(nsd=3_I4B, domainName="BIUNIT")

  CALL Initiate(obj=obj, refElem=refElem, p=2_I4B, q=4_I4B, r=0_I4B, &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)

  CALL OK(SIZE(obj%points, 2) .EQ. 6_I4B, "hexahedron: 2 x 3 x 1 points")

  ! integral of x^2 y^4 over [-1, 1]^3 is (2/3) * (2/5) * 2
  integral = SUM(obj%points(1, :)**2 * obj%points(2, :)**4 &
                 * obj%points(obj%txi + 1, :))
  CALL OK(ABS(integral - 8.0_DFP / 15.0_DFP) .LT. tol, &
          "hexahedron: integrates x^2 y^4")
END BLOCK

END PROGRAM main
