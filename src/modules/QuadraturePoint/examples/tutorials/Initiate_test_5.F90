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
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: quadrangle, order 2 in x and order 4 in y
BLOCK
  TYPE(QuadraturePoint_) :: obj
  TYPE(ReferenceQuadrangle_) :: refElem

  refElem = ReferenceQuadrangle(nsd=2_I4B, domainName="BIUNIT")

  CALL Initiate(obj=obj, refElem=refElem, p=2_I4B, q=4_I4B, r=0_I4B, &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 2: hexahedron, order 2 in x, order 4 in y and order 0 in z
BLOCK
  TYPE(QuadraturePoint_) :: obj
  TYPE(ReferenceHexahedron_) :: refElem

  refElem = ReferenceHexahedron(nsd=3_I4B, domainName="BIUNIT")

  CALL Initiate(obj=obj, refElem=refElem, p=2_I4B, q=4_I4B, r=0_I4B, &
                quadratureType1=qp%GaussLegendre, &
                quadratureType2=qp%GaussLegendre, &
                quadratureType3=qp%GaussLegendre)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

END PROGRAM main
